;;; Life, stage 4: a user interface of its own.  Self-contained: it does not need the earlier stages.
;;;
;;; The state of a game lives in the instance variables of a flavor, LIFE, so that every window can have a game
;;; of its own instead of sharing global variables.  A window class, LIFE-WINDOW, shows one such game.  It is
;;; registered with DEFINE-GAME (so that  :Games Life  and the :Games menu start it) and with
;;; DEFINE-SELECT-ACTIVITY (so that F9 G selects it, as Genera's SELECT key did).

;;; ---- the model: a flavor ------------------------------------------------------------------------------------

(defflavor life
    ((number-cells-on-axis 30)
     game-board
     next-game-board
     (generation 0))
    ()
  :gettable-instance-variables
  :settable-instance-variables
  :inittable-instance-variables)

;;; Like the global version of DO-OVER-LIFE-BOARD, except that the board size is an instance variable.
;;; Note that this macro can be used only in methods of LIFE!
(defmacro do-over-life-board ((x y) &body body)
  `(do ((,y 1 (+ 1 ,y)))
       ((> ,y number-cells-on-axis))
     (do ((,x 1 (+ 1 ,x)))
         ((> ,x number-cells-on-axis))
       ,@body)))

(defun make-life-board (number-cells-on-axis)
  (make-array (list (+ 2 number-cells-on-axis) (+ 2 number-cells-on-axis)) :initial-element 0))

(defmethod (life :after :init) (plist)
  (declare (ignore plist))
  (setq game-board (make-life-board number-cells-on-axis)
        next-game-board (make-life-board number-cells-on-axis)))

(defmethod (life :cell) (x y)
  (aref game-board x y))

(defmethod (life :toggle-cell) (x y)
  (setf (aref game-board x y) (- 1 (aref game-board x y))))

(defmethod (life :clear) ()
  (do-over-life-board (x y) (setf (aref game-board x y) 0))
  (setq generation 0))

(defmethod (life :randomize) ()
  (do-over-life-board (x y) (setf (aref game-board x y) (random 2)))
  (setq generation 0))

(defmethod (life :population) ()
  (let ((n 0))
    (do-over-life-board (x y) (incf n (aref game-board x y)))
    n))

(defmethod (life :step) ()
  (do-over-life-board (x y)
    (let* ((live-neighbors
             (+ (aref game-board x (1- y)) (aref game-board x (1+ y))
                (aref game-board (1- x) y) (aref game-board (1+ x) y)
                (aref game-board (1- x) (1- y)) (aref game-board (1- x) (1+ y))
                (aref game-board (1+ x) (1- y)) (aref game-board (1+ x) (1+ y)))))
      (setf (aref next-game-board x y)
            (if (= 0 (aref game-board x y))
                (if (= live-neighbors 3) 1 0)
                (if (or (= live-neighbors 2) (= live-neighbors 3)) 1 0)))))
  (rotatef game-board next-game-board)
  (incf generation))

;;; ---- the view: a window -------------------------------------------------------------------------------------

(defclass life-window (game-window)
  ((universe :initform (make-instance 'life) :accessor life-universe)
   (running :initform nil :accessor life-running)))

(defmethod initialize-instance :after ((w life-window) &rest args)
  (declare (ignore args))
  (send (life-universe w) :randomize))

(defmethod game-size ((w life-window)) (values 62 26))

;;; The board on the left, the controls to its right.
(defmethod game-layout ((w life-window) iw ih)
  (list (list :board 0 0 (max 10 (- iw 22)) ih)))

;;; The cell size and the corner of the board in an image of PW x PH pixels.
(defun life-geometry (n pw ph)
  (let ((size (max 1 (floor (min pw ph) n))))
    (values size (floor (- pw (* size n)) 2) (floor (- ph (* size n)) 2))))

(defmethod game-render ((w life-window) id image)
  (declare (ignore id))
  (let* ((life (life-universe w)) (n (send life :number-cells-on-axis)))
    (multiple-value-bind (size x0 y0) (life-geometry n (image-width image) (image-height image))
      (image-fill-rect image 0 0 (image-width image) (image-height image) (rgb 18 22 34))
      (image-fill-rect image x0 y0 (* size n) (* size n) (rgb 245 245 235))
      (dotimes (j n)
        (dotimes (i n)
          (when (= 1 (send life :cell (+ i 1) (+ j 1)))
            (image-fill-rect image (+ x0 (* i size)) (+ y0 (* j size))
                             (max 1 (- size 1)) (max 1 (- size 1))
                             (rgb 30 60 120))))))))

(defmethod game-draw-text ((w life-window) screen ix iy iw ih)
  (declare (ignore ih))
  (let* ((board (find :board (game-layout-cache w) :key #'car))
         (tx (+ (nth 1 board) (nth 3 board) 2))
         (life (life-universe w)) (limit (+ ix iw)))
    (game-text screen iy (+ ix tx) "LIFE" (tc :fg) (tc :bg) +bold+ limit)
    (game-text screen (+ iy 2) (+ ix tx) (format nil "Generation ~D" (send life :generation)) (tc :fg) (tc :bg) 0 limit)
    (game-text screen (+ iy 3) (+ ix tx) (format nil "Live cells ~D" (send life :population)) (tc :fg) (tc :bg) 0 limit)
    (game-button w screen ix iy 5 tx "Step" :step limit)
    (game-button w screen ix iy 6 tx (if (life-running w) "Stop" "Run") :run limit (life-running w))
    (game-button w screen ix iy 7 tx "Random" :random limit)
    (game-button w screen ix iy 8 tx "Clear" :clear limit)))

(defmethod game-action ((w life-window) action)
  (let ((life (life-universe w)))
    (case action
      (:step (send life :step))
      (:run (setf (life-running w) (not (life-running w))))
      (:random (send life :randomize))
      (:clear (send life :clear) (setf (life-running w) nil)))
    (game-changed w)))

(defmethod game-key ((w life-window) key)
  (let ((c (key-code key)))
    (cond ((eql c (char-code #\s)) (game-action w :step) t)
          ((eql c (char-code #\r)) (game-action w :random) t)
          ((eql c (char-code #\c)) (game-action w :clear) t)
          ((eql c (char-code #\Space)) (game-action w :run) t)
          (t nil))))

;;; A click on the board toggles a cell.
(defmethod game-click ((w life-window) id px py kind button)
  (declare (ignore id))
  (when (and (eq kind :press) (= button 0))
    (let* ((life (life-universe w)) (n (send life :number-cells-on-axis))
           (image (game-view-image w :board)))
      (multiple-value-bind (size x0 y0) (life-geometry n (image-width image) (image-height image))
        (let ((i (floor (- px x0) size)) (j (floor (- py y0) size)))
          (when (and (< -1 i n) (< -1 j n))
            (send life :toggle-cell (+ i 1) (+ j 1))
            (game-changed w))))))
  t)

(defmethod game-help ((w life-window))
  "S step  Space run/stop  R random  C clear  click a cell to toggle it  Q quit")

(defmethod game-interval ((w life-window)) (and (life-running w) 150))

(defmethod game-tick ((w life-window))
  (send (life-universe w) :step)
  t)

;;; ---- starting it ---------------------------------------------------------------------------------------------

(define-game :life "Life" 'life-window "Conway's game of Life: run it, step it, click cells to toggle them")

(define-select-activity #\G "Life"
  (lambda (w) (typep w 'life-window))
  (lambda (wm) (open-game wm :life)))
