;;;; tutorial-tests.lisp -- the code of the Program Development Tutorial (examples/tutorial/) really works.
;;;; Run from the source root; the files are loaded from examples/tutorial/.

(in-package :cl)

(defun %tut-file (name) (%string-concat "examples/tutorial/" name))

;;; Put a pattern on the inner board: CELLS is a list of (x . y).  (Plain loops: the file is read before
;;; life-1-basic.lisp defines DO-OVER-BOARD.)
(defun %tut-set-board (cells)
  (dotimes (y 30) (dotimes (x 30) (setf (aref *game-board* (+ x 1) (+ y 1)) 0)))
  (dolist (c cells) (setf (aref *game-board* (car c) (cdr c)) 1)))

(defun %tut-live-cells ()
  (let ((l nil))
    (dotimes (y 30) (dotimes (x 30) (when (= 1 (aref *game-board* (+ x 1) (+ y 1))) (push (cons (+ x 1) (+ y 1)) l))))
    (sort l #'< :key (lambda (c) (+ (* 100 (cdr c)) (car c))))))

(deftest tutorial-life-basic
  (load (%tut-file "life-1-basic.lisp"))
  (is-equal 32 (array-dimension *game-board* 0))
  ;; a blinker oscillates with period two
  (%tut-set-board '((5 . 6) (6 . 6) (7 . 6)))
  (calculate-next-board)
  (is-equal '((6 . 5) (6 . 6) (6 . 7)) (%tut-live-cells))
  (calculate-next-board)
  (is-equal '((5 . 6) (6 . 6) (7 . 6)) (%tut-live-cells))
  ;; a block is stable
  (%tut-set-board '((2 . 2) (3 . 2) (2 . 3) (3 . 3)))
  (calculate-next-board)
  (is-equal '((2 . 2) (3 . 2) (2 . 3) (3 . 3)) (%tut-live-cells))
  ;; a glider moves one cell diagonally in four generations
  (%tut-set-board '((2 . 1) (3 . 2) (1 . 3) (2 . 3) (3 . 3)))
  (dotimes (i 4) (calculate-next-board))
  (is-equal '((3 . 2) (4 . 3) (2 . 4) (3 . 4) (4 . 4)) (%tut-live-cells))
  ;; a cell on the border has fewer neighbours: a lone corner cell dies
  (%tut-set-board '((1 . 1)))
  (calculate-next-board)
  (is-equal nil (%tut-live-cells))
  ;; the text display
  (%tut-set-board '((1 . 1) (2 . 1)))
  (setq *generation* 0)
  (let ((out (with-output-to-string (*standard-output*) (display-game-board))))
    (is (search "Generation 0" out))
    (is (search "XX" out)))
  (let ((out (with-output-to-string (*standard-output*) (play-life-game 2))))
    (is (search "Generation 2" out))))

(deftest tutorial-life-graphics-and-commands
  (load (%tut-file "life-1-basic.lisp"))
  (load (%tut-file "life-2-graphics.lisp"))
  (%tut-set-board '((1 . 1) (30 . 30)))
  (let ((image (draw-game-board)))
    (is-equal (* *cell-size* 30) (image-width image))
    (is-equal (rgb 30 60 120) (image-pixel image 1 1))                        ; the live cell at the top left
    (is-equal (rgb 245 245 235) (image-pixel image (* 5 *cell-size*) 1))       ; a dead one
    (is-equal (rgb 30 60 120) (image-pixel image (- (* 30 *cell-size*) 3) (- (* 30 *cell-size*) 3))))
  (load (%tut-file "life-3-commands.lisp"))
  (let ((out (with-output-to-string (*standard-output*) (execute-command-line "play life 2"))))
    (is (search "Generation 2" out))
    (is (not (search "Generation 3" out))))
  ;; abbreviated, with the default number of generations
  (let ((out (with-output-to-string (*standard-output*) (execute-command-line "pl l"))))
    (is (search "Generation 3" out)))
  ;; the argument is checked as an integer of at least 1
  (is (nth-value 1 (ignore-errors (execute-command-line "play life 0")))))

(deftest tutorial-life-window
  (load (%tut-file "life-4-window.lisp"))
  ;; the model: a flavor, driven by messages
  (let ((life (make-instance 'life :number-cells-on-axis 10)))
    (is-equal 0 (send life :population))
    (send life :toggle-cell 3 4) (send life :toggle-cell 4 4) (send life :toggle-cell 5 4)
    (is-equal 3 (send life :population))
    (send life :step)
    (is-equal 1 (send life :generation))
    (is-equal '(1 1 1) (list (send life :cell 4 3) (send life :cell 4 4) (send life :cell 4 5)))
    (send life :clear)
    (is-equal 0 (send life :population))
    ;; two instances do not share state
    (let ((other (make-instance 'life :number-cells-on-axis 10)))
      (send other :toggle-cell 1 1)
      (is-equal 1 (send other :population))
      (is-equal 0 (send life :population))))
  ;; the window, in the window system
  (multiple-value-bind (wm lw) (make-test-wm 30 90)
    (declare (ignore lw))
    (let ((w (open-game wm :life)))
      (wm-draw wm)
      (is (typep w 'life-window))
      (is (screen-has wm "Generation 0"))
      (wm-feed wm "c") (wm-draw wm)
      (is-equal 0 (send (life-universe w) :population))
      (let ((lay (find :board (game-layout-cache w) :key #'car)))      ; a click toggles the cell under it
        (wm-handle-event wm (list :mouse :press (+ (window-x w) 1 (nth 1 lay) 5) (+ (window-y w) 1 (nth 2 lay) 5) 0 0))
        (is-equal 1 (send (life-universe w) :population)))
      (wm-feed wm "s") (wm-draw wm)
      (is-equal 1 (send (life-universe w) :generation))               ; one live cell dies: nothing left
      (is (screen-has wm "Generation 1"))
      (wm-feed wm " ")
      (is-equal 150 (game-interval w))                                 ; running
      (%frames wm 4)
      (is (> (send (life-universe w) :generation) 1))))
  (is (find :life *games* :key #'car))
  (is (find #\G *select-activities* :key #'car)))

(deftest tutorial-life-system-and-logical-pathnames
  (setf (logical-pathname-translations "TUTORIAL") '(("EXAMPLES;*.*" "examples/tutorial/*.*")))
  (is (probe-file "TUTORIAL:EXAMPLES;LIFE.SYSTEM"))
  (load "TUTORIAL:EXAMPLES;LIFE.SYSTEM")
  (let ((sys (find-system 'life)))
    (is-equal 4 (length (system-components sys)))
    (is (every #'probe-file (system-files 'life))))                  ; found through the translated directory
  (is-equal "LIFE" (load-system 'life :verbose nil))
  (is-equal "LIFE 1.0" (system-version-string 'life))
  (is (fboundp 'play-life-game)))

(deftest tutorial-cpg-islands
  (load (%tut-file "cpg-islands.lisp"))
  (is-equal 2 (count-dinucleotide "CG" "ACGCG"))
  (is-equal 0 (count-dinucleotide "CG" "GCGC" :start 1 :end 2))
  (is-equal 1/2 (gc-fraction "ATGC"))
  (is-equal 0 (cpg-ratio "AAAA"))
  (is-equal 2 (cpg-ratio "CGCGCGCG"))
  (is-equal 0 (cpg-ratio "CCCC"))                                    ; no G
  (let ((islands (scan-cpg-islands (make-test-sequence))))
    (is-equal 1 (length islands))
    (is (<= 240 (car (car islands)) 300))                            ; the island lies at 300-500; windows blur its edges
    (is (>= (cdr (car islands)) 500)))
  (is-equal nil (scan-cpg-islands (make-string 400 :initial-element #\A)))
  (is-equal (scan-cpg-islands (make-test-sequence))
            (scan-sequence-for-cpg-islands (make-bioseq (make-test-sequence) :id "t")))
  (let ((out (with-output-to-string (*standard-output*) (execute-command-line "find cpg islands ATATAT"))))
    (is (search "No CpG islands found." out)))
  (let ((out (with-output-to-string (*standard-output*)
               (execute-command-line (format nil "find cpg isl ~A" (make-test-sequence))))))
    (is (search "CpG island" out))))
