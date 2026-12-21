;;;; crates.lisp -- a warehouse puzzle: push every crate onto a mark.  The puzzle game of the guide "Writing Game Boy Games in NeoGenera".
;;;; Arrows move; A takes back a move (as many as you like); SELECT starts the level again; START goes on when a level is solved.
;;;;
;;;; Lisp solves every level while the game is built: a level that cannot be solved stops the build, and the length of the shortest
;;;; solution becomes the PAR shown on the screen.

(in-package :gb-user)

(defgame crates :title "CRATES")

;;; ---- the levels: # wall, . mark, $ crate, * crate on a mark, @ player, + player on a mark ------------------------------------

(defconst +width+ 10)
(defconst +height+ 8)
(defconst +cells+ 80)

(defparameter *levels*
  '(("##########"
     "##########"
     "###    ###"
     "### $ .###"
     "### @  ###"
     "##########"
     "##########"
     "##########")
    ("##########"
     "##########"
     "##    .###"
     "## $   ###"
     "##  #  ###"
     "## #  @###"
     "##########"
     "##########")
    ("##########"
     "##########"
     "##  .@####"
     "##   $ ###"
     "## .$# ###"
     "##     ###"
     "##########"
     "##########")
    ("##########"
     "##########"
     "##   .  ##"
     "## #    ##"
     "##@$$ # ##"
     "### . # ##"
     "##########"
     "##########")
    ("##########"
     "##@#    ##"
     "## $$  ###"
     "##  .#  ##"
     "##  #   ##"
     "##    #.##"
     "##########"
     "##########")
    ("##########"
     "##    +###"
     "## #$#$ ##"
     "##   #  ##"
     "##  # $ ##"
     "###.  . ##"
     "##########"
     "##########")))

;;; ---- the solver, which runs in Lisp and not on the Game Boy ------------------------------------------------------------------

(defun level-cells (level)
  (coerce (apply #'append (mapcar (lambda (row) (coerce row 'list)) level)) 'vector))

(defun positions-of (characters cells)
  (loop for i below (length cells) when (member (aref cells i) characters) collect i))

(defun solve (level)
  "The shortest list of moves (0 up, 1 down, 2 left, 3 right) that solves LEVEL, or NIL.
A breadth-first search; a state is the player's cell followed by the crates' cells in order."
  (let* ((cells (level-cells level))
         (walls (map 'vector (lambda (c) (eql c #\#)) cells))
         (marks (positions-of '(#\. #\* #\+) cells))
         (start (cons (car (positions-of '(#\@ #\+) cells)) (positions-of '(#\$ #\*) cells)))
         (seen (make-hash-table :test 'equal))
         (steps (list -10 10 -1 1))
         (now (list (list start))))
    (setf (gethash start seen) t)
    (loop while now
          do (let ((next nil))
               (dolist (entry now)
                 (let* ((state (car entry)) (player (car state)) (crates (cdr state)))
                   (when (equal crates marks) (return-from solve (reverse (cdr entry))))
                   (loop for step in steps for move from 0
                         do (let* ((to (+ player step)) (beyond (+ to step)) (push (member to crates)))
                              (unless (or (aref walls to) (and push (or (aref walls beyond) (member beyond crates))))
                                (let ((new (cons to (if push (sort (cons beyond (remove to crates)) #'<) crates))))
                                  (unless (gethash new seen)
                                    (setf (gethash new seen) t)
                                    (push (cons new (cons move (cdr entry))) next))))))))
               (setq now next)))
    nil))
(compile 'solve)

(defparameter *solutions*
  (loop for level in *levels* for n from 1
        collect (or (solve level) (error "Level ~D cannot be solved" n))))

(defconst +levels+ (length *levels*))
(defdata pars u8 (mapcar #'length *solutions*))

;;; ---- pictures: each cell of the warehouse is 16x16 pixels, four tiles ----------------------------------------------------------

(deftiles floor-tiles
  "................" "................" "................" "................"
  "................" "................" "................" ".......-........"
  "................" "................" "................" "................"
  "................" "................" "................" "................")
(deftiles wall-tiles
  "################" "#++++++#+++++++#" "#+-----#+------#" "#+-----#+------#"
  "#+-----#+------#" "#+-----#+------#" "#+-----#+------#" "################"
  "###++++++++#++++" "--#+-------#+---" "--#+-------#+---" "--#+-------#+---"
  "--#+-------#+---" "--#+-------#+---" "--#+-------#+---" "################")
(deftiles mark-tiles
  "................" "................" "................" "...##......##..."
  "...###....###..." "....###..###...." ".....######....." "......####......"
  "......####......" ".....######....." "....###..###...." "...###....###..."
  "...##......##..." "................" "................" "................")
(deftiles crate-tiles
  "################" "#--------------#" "#-############-#" "#-#++++++++++#-#"
  "#-##++++++++##-#" "#-#+#++++++#+#-#" "#-#++#++++#++#-#" "#-#+++#++#+++#-#"
  "#-#++++##++++#-#" "#-#++++##++++#-#" "#-#+++#++#+++#-#" "#-#++#++++#++#-#"
  "#-#+#++++++#+#-#" "#-############-#" "#--------------#" "################")
(deftiles done-tiles
  "################" "#++++++++++++++#" "#+############+#" "#+############+#"
  "#+##########-#+#" "#+#########--#+#" "#+########--##+#" "#+#######--###+#"
  "#+#--###--####+#" "#+##--#--#####+#" "#+###---######+#" "#+####-#######+#"
  "#+############+#" "#+############+#" "#++++++++++++++#" "################")
(deftiles player-tiles
  "................" ".....######....." "....#++++++#...." "...############."
  "....#------#...." "....#-#--#-#...." "....#------#...." ".....#-++-#....."
  "....########...." "...#+######+#..." "..#-#+####+#-#.." "..#-#++++++#-#.."
  "...##++##++##..." "....#++##++#...." "....###..###...." "................")

;;; ---- the warehouse --------------------------------------------------------------------------------------------------------------
;;; A cell holds 0 floor, 1 wall or 2 mark, plus 4 if a crate is on it.

(defconst +wall+ 1)
(defconst +mark+ 2)
(defconst +crate+ 4)

(defdata level-map (array u8 +levels+ +cells+)
  (loop for level in *levels*
        collect (map 'list (lambda (c) (ecase c ((#\Space #\@) 0) (#\# 1) ((#\. #\+) 2) (#\$ 4) (#\* 6))) (level-cells level))))
(defdata level-start u8 (loop for level in *levels* collect (car (positions-of '(#\@ #\+) (level-cells level)))))

(defram cells (array u8 +cells+))
(defram player u8)                      ; the player's cell
(defram level u8)
(defram moves u8)
(defram loose u8)                       ; crates not on a mark

;; The last 128 moves, for taking back: the direction, plus 4 if a crate was pushed.
(defram history (array u8 128))
(defram history-end u8)
(defram history-length u8)

;; What to add to a cell to go up, down, left or right.  Adding 246 to a byte is subtracting 10.
(defdata steps u8 (list (- 256 10) 10 (- 256 1) 1))

;;; ---- drawing --------------------------------------------------------------------------------------------------------------------

(defroutine draw-block ((x u8) (y u8) (tile u8))
  "Four tiles in a square, the top left one at X, Y."
  (set-tile x y tile) (set-tile (+ x 1) y (+ tile 1))
  (set-tile x (+ y 1) (+ tile 2)) (set-tile (+ x 1) (+ y 1) (+ tile 3)))

(defroutine draw-cell ((cell u8))
  (let ((what (aref cells cell)))
    (draw-block (* 2 (rem cell 10)) (+ 2 (* 2 (truncate cell 10)))
                (case what
                  (1 wall-tiles) (2 mark-tiles) (4 crate-tiles) (6 done-tiles) (t floor-tiles)))))

(defroutine draw-player ()
  (let ((x (* 16 (rem player 10))) (y (+ 16 (* 16 (truncate player 10)))))
    (put-sprite 0 x y player-tiles) (put-sprite 1 (+ x 8) y (+ player-tiles 1))
    (put-sprite 2 x (+ y 8) (+ player-tiles 2)) (put-sprite 3 (+ x 8) (+ y 8) (+ player-tiles 3))))

(defroutine draw-moves () (print-number 11 0 (u16 moves) 3))

;;; ---- the rules ------------------------------------------------------------------------------------------------------------------

(defroutine start-level ()
  (screen-off)
  (clear-screen)
  (setf loose 0 moves 0 history-length 0 history-end 0)
  (dotimes (i +cells+)
    (setf (aref cells i) (aref level-map level i))
    (when (= (aref cells i) +crate+) (incf loose))
    (draw-cell i))
  (setf player (aref level-start level))
  (print-at 0 0 "Level") (print-number 6 0 (u16 (+ level 1)) 1)
  (print-at 9 0 "M") (print-at 15 0 "Par") (print-number 18 0 (u16 (aref pars level)) 2)
  (draw-moves)
  (draw-player)
  (screen-on))

(defroutine move-crate ((from u8) (to u8))
  (when (= (aref cells from) +crate+) (decf loose))       ; it was not on a mark
  (decf (aref cells from) +crate+)
  (incf (aref cells to) +crate+)
  (when (= (aref cells to) +crate+) (incf loose))
  (draw-cell from)
  (draw-cell to))

(defroutine remember ((move u8))
  (setf (aref history history-end) move)
  (setf history-end (logand (+ history-end 1) 127))
  (when (< history-length 128) (incf history-length)))

(defroutine try-move ((direction u8))
  (let* ((step (aref steps direction)) (to (+ player step)) (beyond (+ to step)))
    (cond ((= (aref cells to) +wall+) (play-tone 100 1))
          ((>= (aref cells to) +crate+)
           (if (or (= (aref cells beyond) +wall+) (>= (aref cells beyond) +crate+))
               (play-tone 100 1)
               (progn
                 (move-crate to beyond)
                 (remember (+ direction 4))
                 (setf player to)
                 (incf moves)
                 (if (>= (aref cells beyond) 6) (play-tone 784 2) (play-noise #x44 1)))))
          (t (remember direction)
             (setf player to)
             (incf moves)))))

(defroutine take-back ()
  (when (> history-length 0)
    (decf history-length)
    (setf history-end (logand (- history-end 1) 127))
    (let* ((move (aref history history-end)) (step (aref steps (logand move 3))))
      (when (>= move 4) (move-crate (+ player step) player))
      (decf player step)
      (decf moves))))

;;; ---- the game -------------------------------------------------------------------------------------------------------------------

(defroutine play-level ()
  (start-level)
  (while (> loose 0)
    (wait-frame)
    (cond ((pressed up) (try-move 0))
          ((pressed down) (try-move 1))
          ((pressed left) (try-move 2))
          ((pressed right) (try-move 3))
          ((pressed a) (take-back))
          ((pressed select) (start-level)))
    (draw-moves)
    (draw-player)))

(defroutine wait-for-start ()
  (loop (wait-frame) (when (pressed start) (return))))

(defroutine main ()
  (loop
    (hide-sprites)
    (clear-screen)
    (print-at 7 5 "Crates")
    (print-at 4 10 "Press START")
    (wait-for-start)
    (dotimes (n +levels+)
      (setf level n)
      (play-level)
      (play-tone 1047 4)
      (if (<= moves (aref pars level)) (print-at 5 17 "Perfect!") (print-at 6 17 "Solved!"))
      (wait-for-start))
    (hide-sprites)
    (clear-screen)
    (print-at 2 8 "All done. Bravo!")
    (wait-for-start)))
