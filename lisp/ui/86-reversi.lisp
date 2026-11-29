;;;; 86-reversi.lisp -- Reversi against the computer, in the :Games menu.
;;;;
;;;; Two players place discs on an 8x8 board, Black first.  A disc must be placed so that it encloses a line of the
;;;; other player's discs between itself and one of the player's own, in any of the eight directions; the enclosed
;;;; discs turn over.  A player who cannot move passes; when neither can, whoever has more discs wins.
;;;;
;;;; A position is a simple vector of 64 squares (row * 8 + column, row 0 at the top) holding 1 for Black, -1 for
;;;; White and 0 for empty.  The computer searches with negamax and alpha-beta pruning, valuing squares by where
;;;; they are (corners are worth most, the squares next to them least) and counting discs at the end of the game.

(in-package :cl)

;;; ---- the engine -----------------------------------------------------------------------------------------------

(defparameter *rv-rays*
  (let ((v (make-array 64)))
    (dotimes (square 64 v)
      (let ((r (floor square 8)) (c (mod square 8)) (rays nil))
        (dolist (d '((-1 . -1) (-1 . 0) (-1 . 1) (0 . -1) (0 . 1) (1 . -1) (1 . 0) (1 . 1)))
          (let ((ray nil) (nr (+ r (car d))) (nc (+ c (cdr d))))
            (loop while (and (<= 0 nr 7) (<= 0 nc 7))
                  do (setq ray (cons (+ (* nr 8) nc) ray) nr (+ nr (car d)) nc (+ nc (cdr d))))
            (when (cdr ray) (setq rays (cons (nreverse ray) rays)))))   ; a ray of one square can enclose nothing
        (setf (svref v square) rays))))
  "Square -> the lines of squares leading away from it, at least two long.")

(defparameter *rv-weights*
  (coerce '(100 -20  10   5   5  10 -20 100
            -20 -50  -2  -2  -2  -2 -50 -20
             10  -2   1   1   1   1  -2  10
              5  -2   1   0   0   1  -2   5
              5  -2   1   0   0   1  -2   5
             10  -2   1   1   1   1  -2  10
            -20 -50  -2  -2  -2  -2 -50 -20
            100 -20  10   5   5  10 -20 100)
          'vector)
  "What holding each square is worth.")

(defun rv-initial-position ()
  "The starting position: four discs in the middle, Black to move."
  (let ((b (make-array 64 :initial-element 0)))
    (setf (svref b 27) -1 (svref b 36) -1 (svref b 28) 1 (svref b 35) 1)
    b))

(defun %rv-ray-flips (b ray s)
  "How many discs a disc of side S would turn over along RAY (0 unless the line ends in one of S's discs)."
  (let ((n 0))
    (dolist (square ray 0)
      (let ((v (svref b square)))
        (cond ((= v (- s)) (setq n (+ n 1)))
              ((= v s) (return n))
              (t (return 0)))))))

(defun rv-legal-p (b square s)
  "True if side S may place a disc on SQUARE."
  (and (= 0 (svref b square))
       (dolist (ray (svref *rv-rays* square) nil)
         (when (and (= (svref b (car ray)) (- s)) (> (%rv-ray-flips b ray s) 0)) (return t)))))

(defun rv-moves (b s)
  "The squares where side S may place a disc."
  (let ((l nil))
    (loop for square from 63 downto 0 do (when (rv-legal-p b square s) (setq l (cons square l))))
    l))

(defun rv-flip-count (b square s)
  "How many discs placing a disc on SQUARE turns over."
  (let ((n 0)) (dolist (ray (svref *rv-rays* square) n) (setq n (+ n (%rv-ray-flips b ray s))))))

(defun rv-play (b square s)
  "A new position: B after side S places a disc on SQUARE."
  (let ((nb (copy-seq b)))
    (setf (svref nb square) s)
    (dolist (ray (svref *rv-rays* square) nb)
      (let ((n (%rv-ray-flips b ray s)))
        (dotimes (i n) (setf (svref nb (nth i ray)) s))))))

(defun rv-count (b)
  "The number of Black and of White discs."
  (let ((black 0) (white 0))
    (dotimes (i 64) (case (svref b i) (1 (setq black (+ black 1))) (-1 (setq white (+ white 1)))))
    (values black white)))

(defun rv-evaluate (b s)
  "The position's value for side S: the worth of the squares held, less the worth of the opponent's."
  (let ((v 0))
    (dotimes (i 64) (let ((x (svref b i))) (unless (= x 0) (setq v (+ v (* x (svref *rv-weights* i)))))))
    (* v s)))

(defun %rv-final (b s)
  "The value of a finished game for side S: decisive, larger for a bigger margin."
  (multiple-value-bind (black white) (rv-count b)
    (* s 10000 (- black white))))

(defvar *rv-nodes* 0)
(defvar *rv-deadline* nil)

(defun %rv-order (b moves)
  (sort (copy-list moves) #'> :key (lambda (m) (svref *rv-weights* m))))

(defun %rv-search (b s depth alpha beta passed)
  (setq *rv-nodes* (+ 1 *rv-nodes*))
  (when (and *rv-deadline* (= 0 (logand *rv-nodes* 127)) (> (get-internal-real-time) *rv-deadline*))
    (throw 'rv-timeout nil))
  (if (= depth 0)
      (rv-evaluate b s)
      (let ((moves (rv-moves b s)))
        (cond ((null moves)
               (if passed
                   (%rv-final b s)                                      ; neither side can move: the game is over
                   (- (%rv-search b (- s) depth (- beta) (- alpha) t))))
              (t (let ((best (- +mc-inf+)))
                   (dolist (m (%rv-order b moves) best)
                     (let ((v (- (%rv-search (rv-play b m s) (- s) (- depth 1) (- beta) (- (max alpha best)) nil))))
                       (when (> v best) (setq best v))
                       (when (>= best beta) (return best))))))))))

(defparameter *rv-levels*
  ;; level, name, depth, milliseconds (iterative deepening up to the depth), random margin
  '((1 "Beginner" 1 nil 40) (2 "Casual" 2 nil 8) (3 "Club" 8 1000 0) (4 "Strong" 12 3500 0)))

(defun rv-level-name (level) (cadr (assoc level *rv-levels*)))

(defun rv-best-move (b s &optional (level 3))
  "The square the computer chooses for side S in position B at LEVEL (1-4), or NIL if S must pass."
  (let ((moves (rv-moves b s)))
    (when moves
      (let ((v (coerce moves 'vector)))                                 ; equal moves are chosen at random
        (loop for i from (- (length v) 1) downto 1 do (let ((j (random (+ i 1)))) (rotatef (aref v i) (aref v j))))
        (setq moves (%rv-order b (coerce v 'list))))
      (destructuring-bind (lv name depth ms margin) (or (assoc level *rv-levels*) (assoc 3 *rv-levels*))
        (declare (ignore lv name))
        (let ((*rv-nodes* 0))
          (if (null ms)
              (let* ((*rv-deadline* nil)
                     (scored (stable-sort (mapcar (lambda (m) (cons (- (%rv-search (rv-play b m s) (- s) (- depth 1) (- +mc-inf+) +mc-inf+ nil)) m))
                                                  moves)
                                          #'> :key #'car))
                     (near (remove-if (lambda (e) (< (car e) (- (caar scored) margin))) scored)))
                (cdr (nth (random (length near)) near)))
              (let ((*rv-deadline* (+ (get-internal-real-time) (floor (* ms internal-time-units-per-second) 1000)))
                    (best (car moves)))
                (catch 'rv-timeout
                  (loop for d from 1 to depth
                        do (let ((alpha (- +mc-inf+)) (it-best nil))
                             (dolist (m moves)
                               (let ((v (- (%rv-search (rv-play b m s) (- s) (- d 1) (- +mc-inf+) (- alpha) nil))))
                                 (when (or (null it-best) (> v alpha)) (setq alpha v it-best m))))
                             (setq best it-best moves (cons best (remove best moves))))))
                best)))))))

(defun rv-square-name (square) (format nil "~C~D" (code-char (+ 97 (mod square 8))) (+ 1 (floor square 8))))

;;; ---- the game window ------------------------------------------------------------------------------------------

(defclass reversi (game-window)
  ((board :accessor rv-board) (turn :initform 1 :accessor rv-turn)
   (human :initform 1 :accessor rv-human) (level :initform 2 :accessor rv-level)
   (history :initform nil :accessor rv-history)         ; (board turn moves last), before each move
   (moves :initform nil :accessor rv-moves-played)      ; "d3", or "--" for a pass, newest first
   (last :initform nil :accessor rv-last) (hint :initform nil :accessor rv-hint)
   (cursor-square :initform 19 :accessor rv-cursor) (show-cursor :initform nil :accessor rv-show-cursor)
   (state :initform :play :accessor rv-state)           ; :play :think :hint :over
   (think :initform 0 :accessor rv-think)
   (result :initform nil :accessor rv-result)
   (message :initform nil :accessor rv-message)))

(defmethod initialize-instance :after ((w reversi) &rest args)
  (declare (ignore args))
  (rv-new-game w))

(defmethod game-size ((w reversi)) (values 78 28))

(defun %rv-side-name (s) (if (> s 0) "Black" "White"))

(defun rv-new-game (w &optional (human (rv-human w)))
  (setf (rv-board w) (rv-initial-position) (rv-turn w) 1 (rv-human w) human (rv-history w) nil (rv-moves-played w) nil
        (rv-last w) nil (rv-hint w) nil (rv-result w) nil (rv-message w) nil (rv-cursor w) 19)
  (%rv-start-turn w)
  (game-changed w))

(defun %rv-start-turn (w)
  "The side to move passes if it has no move; with no moves for either side the game is over."
  (let ((b (rv-board w)) (s (rv-turn w)))
    (cond ((rv-moves b s)
           (if (= s (rv-human w)) (setf (rv-state w) :play) (setf (rv-state w) :think (rv-think w) 0)))
          ((rv-moves b (- s))
           (setf (rv-message w) (format nil "~:[The computer has~;You have~] no move: pass." (= s (rv-human w)))
                 (rv-moves-played w) (cons "--" (rv-moves-played w)) (rv-turn w) (- s))
           (%rv-start-turn w))
          (t (multiple-value-bind (black white) (rv-count b)
               (let ((mine (if (> (rv-human w) 0) black white)) (theirs (if (> (rv-human w) 0) white black)))
                 (setf (rv-state w) :over
                       (rv-result w) (cond ((> mine theirs) (format nil "You win, ~D to ~D!" mine theirs))
                                           ((< mine theirs) (format nil "The computer wins, ~D to ~D." theirs mine))
                                           (t (format nil "A draw, ~D all." mine))))))))))

(defun rv-place (w square)
  "Play SQUARE for the side to move."
  (let ((b (rv-board w)) (s (rv-turn w)))
    (setf (rv-history w) (cons (list b s (rv-moves-played w) (rv-last w)) (rv-history w))
          (rv-board w) (rv-play b square s) (rv-turn w) (- s) (rv-last w) square
          (rv-moves-played w) (cons (rv-square-name square) (rv-moves-played w))
          (rv-hint w) nil (rv-message w) nil)
    (%rv-start-turn w)
    (game-changed w)))

(defun rv-undo (w)
  "Take back moves until it is the player's turn again."
  (when (and (rv-history w) (not (member (rv-state w) '(:think :hint))))
    (loop (destructuring-bind (b s moves last) (pop (rv-history w))
            (setf (rv-board w) b (rv-turn w) s (rv-moves-played w) moves (rv-last w) last))
          (when (or (= (rv-turn w) (rv-human w)) (null (rv-history w))) (return)))
    (setf (rv-hint w) nil (rv-result w) nil (rv-message w) nil)
    (%rv-start-turn w)
    (game-changed w)))

(defun rv-try (w square)
  "The player chooses SQUARE: play it if it is a legal move."
  (when (eq (rv-state w) :play)
    (setf (rv-cursor w) square)
    (if (rv-legal-p (rv-board w) square (rv-turn w))
        (rv-place w square)
        (progn (setf (rv-message w) "You can't play there: no discs would turn over.") (game-changed w)))))

(defmethod game-interval ((w reversi)) (and (member (rv-state w) '(:think :hint)) 20))

(defmethod game-tick ((w reversi))
  (cond ((= 0 (rv-think w)) (setf (rv-think w) 1) t)
        ((eq (rv-state w) :hint)
         (setf (rv-hint w) (rv-best-move (rv-board w) (rv-turn w) (max 3 (rv-level w))) (rv-state w) :play)
         t)
        (t (let ((m (rv-best-move (rv-board w) (rv-turn w) (rv-level w))))
             (if m (rv-place w m) (%rv-start-turn w))
             t))))

(defmethod game-key ((w reversi) key)
  (let ((c (key-code key)) (ch (%key-char key)))
    (flet ((move-cursor (dr dc)
             (let ((r (floor (rv-cursor w) 8)) (col (mod (rv-cursor w) 8)))
               (setf (rv-cursor w) (+ (* 8 (max 0 (min 7 (+ r dr)))) (max 0 (min 7 (+ col dc))))
                     (rv-show-cursor w) t))
             (game-changed w) t))
      (cond ((eq c :up) (move-cursor -1 0))
            ((eq c :down) (move-cursor 1 0))
            ((eq c :left) (move-cursor 0 -1))
            ((eq c :right) (move-cursor 0 1))
            ((or (eq c :return) (eql ch #\Space)) (setf (rv-show-cursor w) t) (rv-try w (rv-cursor w)) t)
            ((eql ch #\u) (rv-undo w) t)
            ((eql ch #\h) (when (eq (rv-state w) :play) (setf (rv-state w) :hint (rv-think w) 0) (game-changed w)) t)
            ((eql ch #\n) (rv-new-game w) t)
            ((eql ch #\b) (rv-new-game w 1) t)
            ((eql ch #\w) (rv-new-game w -1) t)
            ((and ch (char<= #\1 ch #\4))
             (setf (rv-level w) (- (char-code ch) 48) (rv-message w) (format nil "Level ~A" (rv-level-name (rv-level w))))
             (game-changed w) t)
            (t nil)))))

(defun %rv-square-at-pixel (w px py)
  (let ((img (game-view-image w :board)))
    (+ (* 8 (min 7 (floor (* 8 py) (image-height img)))) (min 7 (floor (* 8 px) (image-width img))))))

(defmethod game-click ((w reversi) id px py kind button)
  (when (and (eq id :board) (eq kind :press) (= button 0))
    (setf (rv-show-cursor w) nil)
    (rv-try w (%rv-square-at-pixel w px py)))
  t)

(defmethod game-hover ((w reversi) id px py)
  (when (and (eq id :board) (eq (rv-state w) :play))
    (let ((square (%rv-square-at-pixel w px py)))
      (when (rv-legal-p (rv-board w) square (rv-turn w))
        (format nil "L: play ~A (turns over ~D)" (rv-square-name square) (rv-flip-count (rv-board w) square (rv-turn w)))))))

(defmethod game-action ((w reversi) action)
  (case action
    (:new (rv-new-game w))
    (:undo (rv-undo w))
    (:hint (game-key w (make-key 104 0)))
    (:side (rv-new-game w (- (rv-human w))))
    (t (when (integerp action) (game-key w (make-key (+ 48 action) 0))))))

(defmethod game-help ((w reversi))
  "Click a square, or arrows+Enter   U undo  H hint  N new  B/W side  1-4 level")

(defmethod game-layout ((w reversi) iw ih)
  (let* ((asp (%cell-aspect)) (rows (max 8 (- ih 1))) (cols (round (* rows asp))) (room (max 16 (- iw 2 30))))
    (when (> cols room) (setq cols room rows (max 8 (min rows (floor cols asp)))))
    (list (list :board 2 0 cols rows))))

(defun %rv-disc (img cx cy r side)
  "A disc of SIDE (1 Black, -1 White) centred on CX, CY: a shadow, the disc, and a highlight."
  (image-disc img (+ cx (* 0.08 r)) (+ cy (* 0.1 r)) r (rgb 10 60 32))
  (if (> side 0)
      (progn (image-disc img cx cy r (rgb 28 28 32))
             (image-disc img (- cx (* 0.3 r)) (- cy (* 0.3 r)) (* 0.35 r) (rgb 70 70 78)))
      (progn (image-disc img cx cy r (rgb 236 234 226))
             (image-disc img (- cx (* 0.3 r)) (- cy (* 0.3 r)) (* 0.35 r) (rgb 255 255 252)))))

(defmethod game-render ((w reversi) id img)
  (declare (ignore id))
  (let* ((pw (image-width img)) (ph (image-height img)) (b (rv-board w))
         (xs (make-array 9)) (ys (make-array 9)))
    (dotimes (i 9) (setf (svref xs i) (floor (* i pw) 8) (svref ys i) (floor (* i ph) 8)))
    (let* ((size (min (- (svref xs 1) (svref xs 0)) (- (svref ys 1) (svref ys 0))))
           (line (max 1 (floor size 24)))
           (show-moves (and (eq (rv-state w) :play) (= (rv-turn w) (rv-human w)))))
      (image-fill-rect img 0 0 pw ph (rgb 30 120 70))
      (dotimes (i 9)                                                    ; the grid
        (image-fill-rect img (min (- pw line) (svref xs i)) 0 line ph (rgb 14 70 40))
        (image-fill-rect img 0 (min (- ph line) (svref ys i)) pw line (rgb 14 70 40)))
      (dolist (p '((2 . 2) (2 . 6) (6 . 2) (6 . 6)))                    ; the four marks
        (image-disc img (svref xs (cdr p)) (svref ys (car p)) (max 1.0 (* size 0.06)) (rgb 14 70 40)))
      (dotimes (square 64)
        (let* ((r (floor square 8)) (c (mod square 8))
               (x0 (svref xs c)) (y0 (svref ys r)) (sw (- (svref xs (+ c 1)) x0)) (sh (- (svref ys (+ r 1)) y0))
               (cx (+ x0 (/ sw 2.0))) (cy (+ y0 (/ sh 2.0))) (v (svref b square)))
          (cond ((/= v 0)
                 (%rv-disc img cx cy (* 0.4 size) v)
                 (when (eql square (rv-last w)) (image-disc img cx cy (max 1.0 (* 0.08 size)) (rgb 220 60 50))))
                ((and show-moves (rv-legal-p b square (rv-turn w)))
                 (image-disc img cx cy (max 1.0 (* 0.1 size)) (if (> (rv-turn w) 0) (rgb 20 80 46) (rgb 120 190 140)))))
          (when (eql square (rv-hint w))
            (image-disc img cx cy (* 0.36 size) (rgb 250 210 70))
            (image-disc img cx cy (* 0.28 size) (rgb 30 120 70)))
          (when (and (rv-show-cursor w) (= square (rv-cursor w)))
            (%frame-rect img x0 y0 sw sh (rgb 60 140 255) (max 1 (floor size 12))))))))
  img)

(defmethod game-draw-text ((w reversi) screen ix iy iw ih)
  (destructuring-bind (id bx by cols rows) (car (game-layout-cache w))
    (declare (ignore id))
    (let ((fg (tc :fg)) (bg (tc :bg)) (limit (+ ix iw)))
      (dotimes (i 8)
        (game-text screen (+ iy by (floor (* (+ i 0.5) rows) 8)) (+ ix bx -2) (format nil "~D" (+ i 1)) fg bg +dim+ limit)
        (when (< (+ by rows) ih)
          (game-text screen (+ iy by rows) (+ ix bx (floor (* (+ i 0.5) cols) 8)) (string (code-char (+ 97 i))) fg bg +dim+ limit)))
      (let ((tx (+ bx cols 3)) (row 0) (human (rv-human w)))
        (flet ((line (text &optional (attr 0))
                 (when (< row ih) (game-text screen (+ iy row) (+ ix tx) text fg bg attr limit))
                 (setq row (+ row 1))))
          (line "Reversi" +bold+)
          (line (format nil "You: ~A  Level: ~A" (%rv-side-name human) (rv-level-name (rv-level w))))
          (multiple-value-bind (black white) (rv-count (rv-board w))
            (line (format nil "Black ~2D    White ~2D" black white)))
          (setq row (+ row 1))
          (line (cond ((eq (rv-state w) :over) (rv-result w))
                      ((eq (rv-state w) :think) "The computer is thinking...")
                      ((eq (rv-state w) :hint) "Looking for a good move...")
                      ((rv-hint w) (format nil "Hint: ~A" (rv-square-name (rv-hint w))))
                      ((rv-message w) (rv-message w))
                      (t (format nil "Your move (~A)." (%rv-side-name human))))
                (logior +bold+ (if (eq (rv-state w) :over) +reverse+ 0)))
          (setq row (+ row 1))
          (let* ((names (reverse (rv-moves-played w))) (pairs nil) (n 1))
            (loop while names
                  do (setq pairs (cons (format nil "~2D. ~4A ~A" n (car names) (or (cadr names) "")) pairs)
                           names (cddr names) n (+ n 1)))
            (dolist (p (reverse (subseq pairs 0 (min (max 0 (- ih row 5)) (length pairs))))) (line p)))
          (let ((r (max row (- ih 4))))
            (let ((col (game-button w screen ix iy r tx "New" :new limit)))
              (setq col (game-button w screen ix iy r col "Undo" :undo limit))
              (game-button w screen ix iy r col "Hint" :hint limit))
            (when (< (+ r 1) ih)
              (game-button w screen ix iy (+ r 1) tx (if (> human 0) "Play White" "Play Black") :side limit))
            (when (< (+ r 2) ih)
              (let ((col (+ tx 6)))
                (game-text screen (+ iy r 2) (+ ix tx) "Level" fg bg 0 limit)
                (dolist (lv '(1 2 3 4))
                  (setq col (game-button w screen ix iy (+ r 2) col (format nil "~D" lv) lv limit (= lv (rv-level w)))))))))))))

(define-game :reversi "Reversi" 'reversi "turn over your opponent's discs, against the computer")
