;;;; 87-mines.lisp -- Mines, in the :Games menu.
;;;;
;;;; A field of covered squares hides some mines.  Uncover a square and it shows how many of its eight neighbours
;;;; hold mines (an empty area opens up by itself); flag the squares you think are mined.  Uncover every square
;;;; without a mine to win.  The first square uncovered is never a mine, nor next to one.
;;;;
;;;; Mines is drawn in text (each square a few coloured cells), so the numbers are sharp in every terminal.

(in-package :cl)

(defparameter *mines-levels*
  '((1 "Beginner" 9 9 10) (2 "Intermediate" 16 16 40) (3 "Expert" 30 16 99))
  "Level, name, width, height, mines.")

(defparameter *mines-number-colors*
  (vector nil (rgb 40 92 210) (rgb 32 132 60) (rgb 204 52 44) (rgb 112 52 176)
          (rgb 150 82 20) (rgb 20 132 144) (rgb 40 40 40) (rgb 120 120 120)))

(defvar *mines-best* nil "Level -> best time in seconds, this session.")

(defclass mines (game-window)
  ((level :initform 1 :accessor mines-level)
   (width :initform 9 :accessor mines-width) (height :initform 9 :accessor mines-height)
   (count :initform 10 :accessor mines-count)
   (mined :accessor mines-mined)                    ; vector of T/NIL
   (shown :accessor mines-shown)                    ; vector of :covered :open :flag
   (placed :initform nil :accessor mines-placed)    ; mines are laid at the first uncovering
   (start :initform nil :accessor mines-start) (finish :initform nil :accessor mines-finish)
   (state :initform :play :accessor mines-state)    ; :play :won :lost
   (boom :initform nil :accessor mines-boom)        ; the square that went off
   (cursor-square :initform 0 :accessor mines-cursor) (show-cursor :initform nil :accessor mines-show-cursor)
   (shown-seconds :initform -1 :accessor mines-shown-seconds)
   (origin :initform nil :accessor mines-origin)))  ; (x y cell-width) of the field in the content area

(defmethod initialize-instance :after ((w mines) &rest args)
  (declare (ignore args))
  (mines-new-game w))

(defun %mines-cell-width (w &optional room)
  "Columns per square: three when they fit in ROOM, else two."
  (if (and room (< room (+ (* 3 (mines-width w)) 26))) 2 3))

(defmethod game-size ((w mines))
  (values (+ 2 2 (* (%mines-cell-width w (and *wm* (- (wm-cols *wm*) 4))) (mines-width w)) 26)
          (max 18 (+ 2 (mines-height w) 3))))

(defun mines-new-game (w &optional (level (mines-level w)))
  (destructuring-bind (lv name width height count) (assoc level *mines-levels*)
    (declare (ignore name))
    (let ((resize (/= lv (mines-level w))))
      (setf (mines-level w) lv (mines-width w) width (mines-height w) height (mines-count w) count
            (mines-mined w) (make-array (* width height) :initial-element nil)
            (mines-shown w) (make-array (* width height) :initial-element :covered)
            (mines-placed w) nil (mines-start w) nil (mines-finish w) nil (mines-state w) :play (mines-boom w) nil
            (mines-cursor w) (+ (* width (floor height 2)) (floor width 2)))
      (when resize (game-fit-window w))))
  (game-changed w))

(defun %mines-neighbours (w i)
  (let ((x (mod i (mines-width w))) (y (floor i (mines-width w))) (l nil))
    (loop for dy from -1 to 1
          do (loop for dx from -1 to 1
                   do (let ((nx (+ x dx)) (ny (+ y dy)))
                        (when (and (or (/= dx 0) (/= dy 0)) (< -1 nx (mines-width w)) (< -1 ny (mines-height w)))
                          (setq l (cons (+ (* ny (mines-width w)) nx) l))))))
    l))

(defun mines-around (w i)
  "How many of square I's neighbours hold mines."
  (count-if (lambda (j) (svref (mines-mined w) j)) (%mines-neighbours w i)))

(defun %mines-lay (w safe)
  "Lay the mines at random, keeping SAFE and its neighbours clear."
  (let* ((keep (cons safe (%mines-neighbours w safe)))
         (free (loop for i below (* (mines-width w) (mines-height w)) unless (member i keep) collect i))
         (v (coerce free 'vector)))
    (dotimes (k (min (mines-count w) (length v)))
      (let ((j (+ k (random (- (length v) k)))))
        (rotatef (aref v k) (aref v j))
        (setf (svref (mines-mined w) (aref v k)) t)))
    (setf (mines-placed w) t (mines-start w) (get-internal-real-time))))

(defun mines-seconds (w)
  "Seconds played so far (or in the finished game)."
  (if (mines-start w)
      (floor (- (or (mines-finish w) (get-internal-real-time)) (mines-start w)) internal-time-units-per-second)
      0))

(defun %mines-end (w state)
  (setf (mines-state w) state (mines-finish w) (get-internal-real-time))
  (when (eq state :won)
    (dotimes (i (length (mines-mined w))) (when (svref (mines-mined w) i) (setf (svref (mines-shown w) i) :flag)))
    (let ((best (cdr (assoc (mines-level w) *mines-best*))) (secs (mines-seconds w)))
      (when (or (null best) (< secs best))
        (setq *mines-best* (cons (cons (mines-level w) secs) (remove (mines-level w) *mines-best* :key #'car)))))))

(defun mines-uncover (w i)
  "Uncover square I (flood-filling an empty area); a mine ends the game."
  (when (and (eq (mines-state w) :play) (eq (svref (mines-shown w) i) :covered))
    (unless (mines-placed w) (%mines-lay w i))
    (if (svref (mines-mined w) i)
        (progn (setf (svref (mines-shown w) i) :open (mines-boom w) i) (%mines-end w :lost))
        (let ((todo (list i)))
          (loop while todo
                do (let ((j (pop todo)))
                     (when (eq (svref (mines-shown w) j) :covered)
                       (setf (svref (mines-shown w) j) :open)
                       (when (= 0 (mines-around w j))
                         (dolist (k (%mines-neighbours w j))
                           (when (eq (svref (mines-shown w) k) :covered) (setq todo (cons k todo))))))))
          (when (= (count :open (mines-shown w)) (- (length (mines-shown w)) (mines-count w)))
            (%mines-end w :won))))
    (game-changed w)))

(defun mines-flag (w i)
  "Put a flag on covered square I, or take it off."
  (when (eq (mines-state w) :play)
    (case (svref (mines-shown w) i)
      (:covered (setf (svref (mines-shown w) i) :flag))
      (:flag (setf (svref (mines-shown w) i) :covered)))
    (game-changed w)))

(defun mines-clear-around (w i)
  "On an uncovered number with as many flags around it: uncover the other neighbours."
  (when (and (eq (mines-state w) :play) (eq (svref (mines-shown w) i) :open))
    (let ((near (%mines-neighbours w i)))
      (when (= (count-if (lambda (j) (eq (svref (mines-shown w) j) :flag)) near) (mines-around w i))
        (dolist (j near) (mines-uncover w j))))))

(defun mines-press (w i)
  "Uncover I, or clear around it when it is already uncovered."
  (if (eq (svref (mines-shown w) i) :open) (mines-clear-around w i) (mines-uncover w i)))

(defun mines-flags-left (w) (- (mines-count w) (count :flag (mines-shown w))))

;; the clock: a tick a quarter second while playing, redrawing only the text when the second changes
(defmethod game-interval ((w mines)) (and (eq (mines-state w) :play) (mines-start w) 250))

(defmethod game-tick ((w mines))
  (let ((s (mines-seconds w)))
    (when (/= s (mines-shown-seconds w)) (setf (mines-shown-seconds w) s) :text)))

(defmethod game-key ((w mines) key)
  (let ((c (key-code key)) (ch (%key-char key)) (mw (mines-width w)) (mh (mines-height w)))
    (flet ((move-cursor (dx dy)
             (let ((x (mod (mines-cursor w) mw)) (y (floor (mines-cursor w) mw)))
               (setf (mines-cursor w) (+ (* mw (max 0 (min (- mh 1) (+ y dy)))) (max 0 (min (- mw 1) (+ x dx))))
                     (mines-show-cursor w) t))
             t))
      (cond ((eq c :up) (move-cursor 0 -1))
            ((eq c :down) (move-cursor 0 1))
            ((eq c :left) (move-cursor -1 0))
            ((eq c :right) (move-cursor 1 0))
            ((or (eq c :return) (eql ch #\Space)) (setf (mines-show-cursor w) t) (mines-press w (mines-cursor w)) t)
            ((eql ch #\f) (setf (mines-show-cursor w) t) (mines-flag w (mines-cursor w)) t)
            ((eql ch #\n) (mines-new-game w) t)
            ((and ch (char<= #\1 ch #\3)) (mines-new-game w (- (char-code ch) 48)) t)
            (t nil)))))

(defun %mines-square-at (w lx ly)
  (let ((o (mines-origin w)))
    (when o
      (destructuring-bind (x0 y0 cw) o
        (let ((x (floor (- lx x0) cw)) (y (- ly y0)))
          (and (>= (- lx x0) 0) (< -1 x (mines-width w)) (< -1 y (mines-height w)) (+ (* y (mines-width w)) x)))))))

(defmethod game-cell-click ((w mines) lx ly kind button)
  (let ((i (%mines-square-at w lx ly)))
    (cond ((not (eq kind :press)) nil)
          ((and (null i) (not (eq (mines-state w) :play))) (mines-new-game w))     ; a click anywhere starts again
          ((null i) nil)
          (t (setf (mines-cursor w) i (mines-show-cursor w) nil)
             (case button
               (0 (mines-press w i))
               (1 (mines-clear-around w i))
               (2 (mines-flag w i)))))))

(defmethod game-cell-hover ((w mines) lx ly)
  (let ((i (%mines-square-at w lx ly)))
    (when (and i (eq (mines-state w) :play))
      (case (svref (mines-shown w) i)
        (:covered "L: uncover   R: flag")
        (:flag "R: remove the flag")
        (t (and (> (mines-around w i) 0) "L or M: uncover the unflagged neighbours, when the flags are all placed"))))))

(defmethod game-action ((w mines) action) (mines-new-game w (if (eq action :new) (mines-level w) action)))

(defmethod game-help ((w mines)) "L open  R flag  Arrows, Space, F  N new  1-3 level")

(defmethod game-layout ((w mines) iw ih) (declare (ignore iw ih)) nil)

(defun %mines-cell (w i cw)
  "Text, foreground, background and attributes of square I."
  (let* ((x (mod i (mines-width w))) (y (floor i (mines-width w))) (odd (= 1 (mod (+ x y) 2)))
         (st (svref (mines-shown w) i)) (mine (svref (mines-mined w) i)) (over (not (eq (mines-state w) :play)))
         (covered (if odd (rgb 92 120 172) (rgb 104 134 186))) (open (if odd (rgb 214 210 196) (rgb 226 222 208))))
    (flet ((cell (ch) (if (= cw 3) (format nil " ~C " ch) (format nil "~C " ch))))
      (cond ((eql i (mines-boom w)) (values (cell #\*) (rgb 0 0 0) (rgb 230 60 50) +bold+))
            ((and over (eq st :flag) (not mine)) (values (cell #\x) (rgb 200 30 30) covered +bold+))
            ((eq st :flag) (values (cell #\F) (rgb 230 40 40) covered +bold+))
            ((and over mine (eq (mines-state w) :lost)) (values (cell #\*) (rgb 20 20 20) open +bold+))
            ((eq st :covered) (values (cell #\Space) (rgb 0 0 0) covered 0))
            (t (let ((n (mines-around w i)))
                 (if (= n 0)
                     (values (cell #\Space) (rgb 0 0 0) open 0)
                     (values (cell (code-char (+ 48 n))) (svref *mines-number-colors* n) open +bold+))))))))

(defmethod game-draw-text ((w mines) screen ix iy iw ih)
  (let* ((cw (%mines-cell-width w (- iw 2))) (fieldw (* cw (mines-width w)))
         (x0 1) (y0 (max 0 (floor (- ih (mines-height w)) 2))) (fg (tc :fg)) (bg (tc :bg)) (limit (+ ix iw)))
    (setf (mines-origin w) (list x0 y0 cw))
    (dotimes (y (mines-height w))
      (when (< (+ y0 y) ih)
        (dotimes (x (mines-width w))
          (let ((i (+ (* y (mines-width w)) x)))
            (multiple-value-bind (text cfg cbg attr) (%mines-cell w i cw)
              (when (and (mines-show-cursor w) (= i (mines-cursor w)))
                (setq cbg (rgb 250 206 84)))
              (game-text screen (+ iy y0 y) (+ ix x0 (* x cw)) text cfg cbg attr limit))))))
    (let ((tx (+ x0 fieldw 3)) (row 0))
      (flet ((line (text &optional (attr 0))
               (when (< row ih) (game-text screen (+ iy row) (+ ix tx) text fg bg attr limit))
               (setq row (+ row 1))))
        (line "Mines" +bold+)
        (line (format nil "~A: ~Dx~D" (cadr (assoc (mines-level w) *mines-levels*)) (mines-width w) (mines-height w)))
        (setq row (+ row 1))
        (line (format nil "Mines left ~3D" (mines-flags-left w)) +bold+)
        (line (format nil "Time       ~3D" (mines-seconds w)))
        (let ((best (cdr (assoc (mines-level w) *mines-best*))))
          (line (if best (format nil "Best       ~3D" best) "")))
        (setq row (+ row 1))
        (line (case (mines-state w)
                (:won (format nil "Cleared in ~D s!" (mines-seconds w)))
                (:lost "Boom! A mine.")
                (t (if (mines-placed w) "" "Click any square.")))
              (if (eq (mines-state w) :play) 0 (logior +bold+ +reverse+)))
        (setq row (+ row 1))
        (game-button w screen ix iy row tx "New game" :new limit)
        (setq row (+ row 2))
        (dolist (lv *mines-levels*)
          (when (< row ih)
            (game-button w screen ix iy row tx (cadr lv) (car lv) limit (= (car lv) (mines-level w))))
          (setq row (+ row 1)))))))

(define-game :mines "Mines" 'mines "uncover the field without setting off a mine")
