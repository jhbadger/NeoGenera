;;;; 85-games.lisp -- games, and the :Games menu that starts them.
;;;;
;;;; A game is a GAME-WINDOW subclass.  Its playing area is one or more images ("views") placed on cells of the
;;;; window, drawn the way the demos draw theirs (terminal graphics in kitty and Ghostty, half blocks elsewhere);
;;;; around them the game writes ordinary text: scores, a move list, clickable buttons and a line of help.  A game
;;;; redraws its views only when something changed (GAME-CHANGED), so an idle game sends nothing to the terminal.
;;;;
;;;;  * Blockfall: falling blocks of four squares; complete rows disappear.
;;;;  * Minichess: Martin Gardner's 5x5 chess against the computer, with drawn pieces.

(in-package :cl)

;;; ---- the registry ---------------------------------------------------------------------------------------------

(defvar *games* nil "Entries (name label class documentation), in menu order.")

(defun define-game (name label class documentation)
  "Register a game for the :Games menu.  NAME is a keyword, LABEL its title, CLASS a GAME-WINDOW subclass."
  (let ((entry (list name label class documentation)))
    (setq *games* (if (assoc name *games*)
                      (mapcar (lambda (e) (if (eq (car e) name) entry e)) *games*)
                      (append *games* (list entry))))
    name))

(defun find-game (name)
  "The game whose name or label starts with NAME (a string or keyword), or NIL."
  (let ((s (string-upcase (string name))))
    (or (assoc (intern s "KEYWORD") *games*)
        (find-if (lambda (e) (or (%word-prefix-p s (symbol-name (car e))) (%word-prefix-p s (string-upcase (cadr e)))))
                 *games*))))

;;; ---- the game window ------------------------------------------------------------------------------------------

(defclass game-window (window)
  ((views :initform nil :accessor game-views)          ; (id image cols rows)
   (layout :initform nil :accessor game-layout-cache)  ; (id x y cols rows), cells relative to the content area
   (dirty :initform t :accessor game-dirty)            ; the views must be drawn again
   (buttons :initform nil :accessor game-buttons)))    ; (row col0 col1 action label), drawn this time

(defgeneric game-layout (window iw ih)
  (:documentation "Where the views go in a content area IW x IH cells (the help line excluded): a list of
(id x y cols rows)."))
(defgeneric game-render (window id image)
  (:documentation "Draw the view ID on IMAGE (its pixels: IMAGE-WIDTH x IMAGE-HEIGHT)."))
(defgeneric game-draw-text (window screen ix iy iw ih)
  (:documentation "Write the game's text (scores, buttons, labels) around the views; GAME-BUTTON makes buttons."))
(defgeneric game-key (window key)
  (:documentation "Handle a key; true if the game used it."))
(defgeneric game-click (window id px py kind button)
  (:documentation "A mouse press or release (KIND) of BUTTON at pixel PX, PY of view ID."))
(defgeneric game-action (window action)
  (:documentation "Do what a button made by GAME-BUTTON stands for."))
(defgeneric game-help (window)
  (:documentation "The help line at the bottom of the window."))
(defgeneric game-hover (window id px py)
  (:documentation "Mouse documentation for pixel PX, PY of view ID, or NIL."))
(defgeneric game-interval (window)
  (:documentation "Milliseconds between GAME-TICKs, or NIL while nothing moves on its own."))
(defgeneric game-tick (window)
  (:documentation "Advance the game by one tick; true if it changed."))
(defgeneric game-size (window)
  (:documentation "The window size (width height) the game would like."))
(defgeneric game-cell-click (window lx ly kind button)
  (:documentation "A mouse press or release at content cell LX, LY outside the views and buttons (for games drawn
in text)."))
(defgeneric game-pixel-budget (window)
  (:documentation "How many pixels a view of the game may have in kitty and Ghostty (more for detailed pictures)."))
(defgeneric game-cell-hover (window lx ly)
  (:documentation "Mouse documentation for content cell LX, LY outside the views and buttons, or NIL."))

(defmethod game-layout ((w game-window) iw ih) (list (list :main 0 0 iw ih)))
(defmethod game-render ((w game-window) id image) (declare (ignore id image)) nil)
(defmethod game-draw-text ((w game-window) screen ix iy iw ih) (declare (ignore screen ix iy iw ih)) nil)
(defmethod game-key ((w game-window) key) (declare (ignore key)) nil)
(defmethod game-click ((w game-window) id px py kind button) (declare (ignore id px py kind button)) nil)
(defmethod game-action ((w game-window) action) (declare (ignore action)) nil)
(defmethod game-help ((w game-window)) "Q quit")
(defmethod game-hover ((w game-window) id px py) (declare (ignore id px py)) nil)
(defmethod game-interval ((w game-window)) nil)
(defmethod game-tick ((w game-window)) nil)
(defmethod game-size ((w game-window)) (values 60 24))
(defmethod game-cell-click ((w game-window) lx ly kind button) (declare (ignore lx ly kind button)) nil)
(defmethod game-cell-hover ((w game-window) lx ly) (declare (ignore lx ly)) nil)
(defmethod game-pixel-budget ((w game-window)) 160000)

(defun game-changed (w)
  "Note that the game's views must be drawn again."
  (setf (game-dirty w) t))

(defun %game-pixel-size (cols rows &optional (budget 160000))
  "Pixel size of an image covering COLS x ROWS cells with (nearly) square pixels, at most BUDGET pixels.  Games
redraw only when they change, so they can afford more pixels than the demos."
  (if (eq *graphics* :kitty)
      (let* ((pw (* cols *cell-pixel-width*)) (ph (* rows *cell-pixel-height*)))
        (if (<= (* pw ph) budget)
            (values pw ph)
            (let ((f (sqrt (/ budget (* pw ph)))))
              (values (max 1 (floor (* pw f))) (max 1 (floor (* ph f)))))))
      (values (* cols 2) (* rows 4))))

(defun %cell-aspect ()
  "How many cells wide a square is per cell of height."
  (if (eq *graphics* :kitty) (/ *cell-pixel-height* (max 1 *cell-pixel-width*)) 2))

(defun %game-ensure-view (w id cols rows)
  "The image for view ID, made (and the game marked changed) when the view is new or its size changed."
  (let ((v (assoc id (game-views w))))
    (multiple-value-bind (pw ph) (%game-pixel-size cols rows (game-pixel-budget w))
      (if (and v (= cols (caddr v)) (= rows (cadddr v))
               (= pw (image-width (cadr v))) (= ph (image-height (cadr v))))
          (cadr v)
          (let ((img (make-image pw ph (rgb 0 0 0))))
            (when v (forget-image (cadr v)))
            (setf (game-views w) (cons (list id img cols rows) (remove id (game-views w) :key #'car))
                  (game-dirty w) t)
            img)))))

(defun game-view-image (w id) (cadr (assoc id (game-views w))))

(defun game-text (screen row col string fg bg attr limit)
  "Write STRING at ROW, COL, cut off before column LIMIT."
  (let ((n (min (length string) (max 0 (- limit col)))))
    (when (> n 0) (screen-draw-string screen row col string fg bg attr 0 n))))

(defun game-button (w screen ix iy row col label action &optional (limit 100000) active)
  "Draw a clickable button [LABEL] at content ROW, COL (shown reversed when ACTIVE); returns the column after it."
  (let* ((text (format nil "[~A]" label)) (end (+ col (length text))))
    (when (<= (+ ix end) limit)
      (game-text screen (+ iy row) (+ ix col) text (tc :fg) (tc :bg) (if active +reverse+ +bold+) limit)
      (setf (game-buttons w) (cons (list row col end action label) (game-buttons w))))
    (+ end 1)))

(defmethod window-draw-content ((w game-window) screen ix iy iw ih focused)
  (declare (ignore focused))
  (screen-fill screen iy ix ih iw 32 (tc :fg) (tc :bg) 0)
  (setf (game-buttons w) nil (window-content-height w) 0)
  (when (and (> iw 4) (> ih 2))
    (let ((layout (remove-if-not (lambda (v) (and (> (nth 3 v) 0) (> (nth 4 v) 0))) (game-layout w iw (- ih 1)))))
      (setf (game-layout-cache w) layout)
      (dolist (v layout) (%game-ensure-view w (car v) (nth 3 v) (nth 4 v)))
      (when (game-dirty w)
        (setf (game-dirty w) nil)
        (dolist (v layout)
          (let ((img (game-view-image w (car v))))
            (game-render w (car v) img)
            (image-changed img))))
      (dolist (v layout)
        (destructuring-bind (id x y cols rows) v
          (draw-image-cells screen (+ iy y) (+ ix x) (game-view-image w id) cols rows)))
      (game-draw-text w screen ix iy iw (- ih 1))))
  (when (> ih 0)
    (let ((help (game-help w)))
      (game-text screen (+ iy ih -1) (+ ix 1) help (tc :fg) (tc :bg) +dim+ (+ ix iw)))))

(defun %game-view-at (w lx ly)
  "The view under content cell LX, LY and the pixel there: (values id px py), or NIL."
  (dolist (v (game-layout-cache w) nil)
    (destructuring-bind (id x y cols rows) v
      (when (and (>= lx x) (< lx (+ x cols)) (>= ly y) (< ly (+ y rows)))
        (let ((img (game-view-image w id)))
          (when img
            (return (values id
                            (floor (* (+ (- lx x) 0.5) (image-width img)) cols)
                            (floor (* (+ (- ly y) 0.5) (image-height img)) rows)))))))))

(defun %game-button-at (w lx ly)
  (find-if (lambda (b) (and (= ly (car b)) (>= lx (cadr b)) (< lx (caddr b)))) (game-buttons w)))

(defmethod window-mouse ((w game-window) kind lx ly button mods)
  (declare (ignore mods))
  (let ((b (and (eq kind :press) (= button 0) (%game-button-at w lx ly))))
    (if b
        (game-action w (nth 3 b))
        (when (member kind '(:press :release))
          (multiple-value-bind (id px py) (%game-view-at w lx ly)
            (if id (game-click w id px py kind button) (game-cell-click w lx ly kind button))))))
  t)

(defmethod window-hover-doc ((w game-window) lx ly)
  (let ((b (%game-button-at w lx ly)))
    (if b
        (format nil "L: ~A" (nth 4 b))
        (multiple-value-bind (id px py) (%game-view-at w lx ly)
          (if id (game-hover w id px py) (game-cell-hover w lx ly))))))

(defmethod window-key ((w game-window) key)
  (cond ((game-key w key) t)
        ((and (eql (key-code key) 113) (zerop (key-mods key))) (wm-close-window (window-wm w) w) t)
        (t nil)))

(defmethod window-frame-interval ((w game-window)) (game-interval w))

(defmethod window-animate ((w game-window))
  ;; GAME-TICK returns :TEXT when only the text changed (a clock): the window is redrawn, the views are not
  (let ((r (game-tick w)))
    (when (and r (not (eq r :text))) (setf (game-dirty w) t))
    (or r (game-dirty w))))

(defmethod window-close ((w game-window))
  (dolist (v (game-views w)) (forget-image (cadr v)))
  (setf (game-views w) nil)
  t)

(defun game-fit-window (w)
  "Give game window W the size GAME-SIZE asks for now (as far as the screen allows), keeping its centre."
  (let ((wm (window-wm w)))
    (when wm
      (multiple-value-bind (gw gh) (game-size w)
        (let* ((nw (min gw (- (wm-cols wm) 2))) (nh (min gh (wm-area-height wm)))
               (cx (+ (window-x w) (floor (window-w w) 2))) (cy (+ (window-y w) (floor (window-h w) 2))))
          (setf (window-w w) nw (window-h w) nh
                (window-x w) (max 0 (min (- (wm-cols wm) nw) (- cx (floor nw 2))))
                (window-y w) (max 0 (min (- (wm-area-height wm) nh) (- cy (floor nh 2)))))
          (wm-fit wm w)
          (window-resized w)
          (setf (wm-dirty wm) t))))))

(defun open-game (wm name)
  "Open a window playing the game NAME (see *GAMES*)."
  (let ((e (find-game name)))
    (unless e (error "No game named ~A; there are ~{~A~^, ~}" name (mapcar (lambda (d) (string-downcase (symbol-name (car d)))) *games*)))
    (let ((win (make-instance (caddr e) :title (cadr e))))
      (multiple-value-bind (gw gh) (game-size win)
        (let ((w (min gw (- (wm-cols wm) 2))) (h (min gh (wm-area-height wm))))
          (setf (window-w win) w (window-h win) h
                (window-x win) (max 0 (floor (- (wm-cols wm) w) 2)) (window-y win) (max 0 (floor (- (wm-area-height wm) h) 2)))))
      (wm-add-window wm win)
      (wm-raise wm win)
      win)))

(defun games-menu (wm)
  "Pop up the menu of games; choosing one opens it."
  (let* ((width (reduce #'max (mapcar (lambda (e) (length (cadr e))) *games*) :initial-value 0))
         (items (mapcar (lambda (e) (cons (format nil "~A  ~A" (%pad-to (cadr e) width) (cadddr e)) (car e))) *games*))
         (mw (+ 4 (reduce #'max (mapcar (lambda (i) (length (car i))) items) :initial-value 0))))
    (wm-popup-menu wm items (max 0 (floor (- (wm-cols wm) mw) 2)) (max 0 (floor (- (wm-area-height wm) (length items) 2) 2))
                   (lambda (name) (open-game wm name))
                   :title "Games")))

(defun %key-char (key)
  "The key as a lower-case character when it is a plain (unmodified) character key, else NIL."
  (let ((c (key-code key)))
    (and (integerp c) (zerop (logand (key-mods key) (logior +ctrl+ +meta+))) (< c 1114112)
         (char-downcase (code-char c)))))

;;; ---- drawing helpers ------------------------------------------------------------------------------------------

(defun %shade (color f)
  "COLOR (from RGB) with each component scaled by F (above 1 towards white)."
  (let* ((c (%color-bits color)) (r (floor c 65536)) (g (mod (floor c 256) 256)) (b (mod c 256)))
    (flet ((s (v) (if (<= f 1) (round (* v f)) (min 255 (round (+ v (* (- 255 v) (- f 1))))))))
      (rgb (s r) (s g) (s b)))))

(defun image-fill-polygon (image points color)
  "Fill the polygon through POINTS, a list of (x . y), with COLOR (even-odd rule, one scan line per pixel row)."
  (let* ((ys (mapcar #'cdr points))
         (y0 (max 0 (floor (reduce #'min ys)))) (y1 (min (- (image-height image) 1) (ceiling (reduce #'max ys))))
         (edges (let ((l nil) (prev (car (last points))))
                  (dolist (p points) (setq l (cons (cons prev p) l) prev p))
                  l)))
    (loop for y from y0 to y1
          do (let ((yc (+ y 0.5)) (xs nil))
               (dolist (e edges)
                 (let ((ax (car (car e))) (ay (cdr (car e))) (bx (car (cdr e))) (by (cdr (cdr e))))
                   (when (or (and (<= ay yc) (< yc by)) (and (<= by yc) (< yc ay)))
                     (setq xs (cons (+ ax (/ (* (- yc ay) (- bx ax)) (- by ay))) xs)))))
               (setq xs (sort xs #'<))
               (loop while (cdr xs)
                     do (let ((xa (round (car xs))) (xb (round (cadr xs))))
                          (when (> xb xa) (image-fill-rect image xa y (- xb xa) 1 color))
                          (setq xs (cddr xs))))))
    image))

(defun %frame-rect (img x y w h color thick)
  (image-fill-rect img x y w thick color)
  (image-fill-rect img x (- (+ y h) thick) w thick color)
  (image-fill-rect img x y thick h color)
  (image-fill-rect img (- (+ x w) thick) y thick h color))

;;; ---- Blockfall ------------------------------------------------------------------------------------------------
;;; A well 10 wide and 20 deep.  Pieces of four squares fall one row per gravity step; a piece that rests on
;;; something for half a second locks, full rows flash and are removed, and every ten rows the level (and the
;;; speed) goes up.  Pieces come from a shuffled bag of all seven, so no piece is ever long in coming.

(defconstant +bf-width+ 10)
(defconstant +bf-height+ 20)
(defconstant +bf-tick+ 25 "Milliseconds per tick.")

(defparameter *bf-shapes*
  ;; name, size of the box it turns in, cells of the first orientation (x . y)
  '((:i 4 ((0 . 1) (1 . 1) (2 . 1) (3 . 1)))
    (:o 2 ((0 . 0) (1 . 0) (0 . 1) (1 . 1)))
    (:t 3 ((1 . 0) (0 . 1) (1 . 1) (2 . 1)))
    (:s 3 ((1 . 0) (2 . 0) (0 . 1) (1 . 1)))
    (:z 3 ((0 . 0) (1 . 0) (1 . 1) (2 . 1)))
    (:j 3 ((0 . 0) (0 . 1) (1 . 1) (2 . 1)))
    (:l 3 ((2 . 0) (0 . 1) (1 . 1) (2 . 1)))))

(defparameter *bf-colors*
  (vector (rgb 14 16 28)                                    ; empty
          (rgb 186 120 240) (rgb 246 128 104) (rgb 88 200 190) (rgb 240 196 84)
          (rgb 96 150 245) (rgb 140 210 100) (rgb 240 130 190)))

(defun %bf-rotations (size cells)
  "The four orientations of CELLS, turning clockwise in a SIZE x SIZE box."
  (let ((l (list cells)))
    (dotimes (i 3)
      (setq l (cons (mapcar (lambda (c) (cons (- size 1 (cdr c)) (car c))) (car l)) l)))
    (coerce (reverse l) 'vector)))

(defparameter *bf-pieces*
  (coerce (mapcar (lambda (s) (%bf-rotations (cadr s) (caddr s))) *bf-shapes*) 'vector)
  "Piece number -> vector of four orientations, each a list of (x . y).")

(defvar *bf-high-score* 0)

(defclass blockfall (game-window)
  ((well :accessor bf-well)                            ; +bf-width+ x +bf-height+ colour numbers, row 0 at the top
   (piece :initform 0 :accessor bf-piece) (rot :initform 0 :accessor bf-rot)
   (px :initform 0 :accessor bf-px) (py :initform 0 :accessor bf-py)
   (bag :initform nil :accessor bf-bag) (next :initform 0 :accessor bf-next)
   (hold :initform nil :accessor bf-hold) (held :initform nil :accessor bf-held)
   (score :initform 0 :accessor bf-score) (lines :initform 0 :accessor bf-lines) (level :initform 1 :accessor bf-level)
   (state :initform :play :accessor bf-state)          ; :play :clearing :paused :over
   (fall :initform 0 :accessor bf-fall)                 ; ticks since the piece last fell
   (lock :initform 0 :accessor bf-lock)                 ; ticks it has rested on something
   (resets :initform 0 :accessor bf-resets)             ; moves that put off locking, for this piece
   (clearing :initform nil :accessor bf-clearing) (flash :initform 0 :accessor bf-flash)))

(defmethod initialize-instance :after ((w blockfall) &rest args)
  (declare (ignore args))
  (bf-new-game w))

(defmethod game-size ((w blockfall)) (values 68 26))

(defun %bf-cell (w x y) (aref (bf-well w) (+ (* y +bf-width+) x)))

(defun %bf-from-bag (w)
  (when (null (bf-bag w))
    (let ((v (vector 0 1 2 3 4 5 6)))
      (loop for i from 6 downto 1 do (let ((j (random (+ i 1)))) (rotatef (aref v i) (aref v j))))
      (setf (bf-bag w) (coerce v 'list))))
  (pop (bf-bag w)))

(defun bf-new-game (w)
  (setf (bf-well w) (make-array (* +bf-width+ +bf-height+) :initial-element 0)
        (bf-bag w) nil (bf-hold w) nil (bf-score w) 0 (bf-lines w) 0 (bf-level w) 1
        (bf-state w) :play (bf-clearing w) nil)
  (setf (bf-next w) (%bf-from-bag w))
  (%bf-spawn w (%bf-from-bag w))
  (game-changed w))

(defun %bf-cells (piece rot) (aref (aref *bf-pieces* piece) (mod rot 4)))

(defun %bf-fits (w piece rot px py)
  (dolist (c (%bf-cells piece rot) t)
    (let ((x (+ px (car c))) (y (+ py (cdr c))))
      (when (or (< x 0) (>= x +bf-width+) (>= y +bf-height+)
                (and (>= y 0) (/= 0 (%bf-cell w x y))))
        (return nil)))))

(defun %bf-spawn (w piece)
  (setf (bf-piece w) piece (bf-rot w) 0 (bf-px w) (if (= piece 1) 4 3) (bf-py w) (if (= piece 0) -1 0)
        (bf-fall w) 0 (bf-lock w) 0 (bf-resets w) 0 (bf-held w) nil)
  (unless (%bf-fits w piece 0 (bf-px w) (bf-py w))
    (setf (bf-state w) :over)
    (setq *bf-high-score* (max *bf-high-score* (bf-score w)))))

(defun %bf-gravity (w)
  "Ticks between falls at the current level."
  (max 1 (round (* 32 (expt 0.8 (- (bf-level w) 1))))))

(defun %bf-grounded (w) (not (%bf-fits w (bf-piece w) (bf-rot w) (bf-px w) (+ 1 (bf-py w)))))

(defun %bf-moved (w)
  "A move or turn succeeded: a resting piece gets more time before it locks (up to 15 times)."
  (when (and (> (bf-lock w) 0) (< (bf-resets w) 15))
    (setf (bf-lock w) 0 (bf-resets w) (+ 1 (bf-resets w))))
  (game-changed w)
  t)

(defun bf-shift (w dx)
  (when (%bf-fits w (bf-piece w) (bf-rot w) (+ (bf-px w) dx) (bf-py w))
    (setf (bf-px w) (+ (bf-px w) dx))
    (%bf-moved w)))

(defun bf-turn (w dir)
  "Turn the piece (DIR 1 clockwise, -1 the other way), moving it sideways or up a little if it would not fit."
  (let ((rot (mod (+ (bf-rot w) dir) 4)))
    (dolist (kick '((0 . 0) (-1 . 0) (1 . 0) (-2 . 0) (2 . 0) (0 . -1) (-1 . -1) (1 . -1)) nil)
      (let ((x (+ (bf-px w) (car kick))) (y (+ (bf-py w) (cdr kick))))
        (when (%bf-fits w (bf-piece w) rot x y)
          (setf (bf-rot w) rot (bf-px w) x (bf-py w) y)
          (return (%bf-moved w)))))))

(defun bf-soft-drop (w)
  (if (%bf-grounded w)
      (%bf-lock-piece w)
      (progn (setf (bf-py w) (+ 1 (bf-py w)) (bf-fall w) 0 (bf-score w) (+ 1 (bf-score w)))
             (game-changed w)))
  t)

(defun %bf-drop-distance (w)
  (let ((d 0))
    (loop while (%bf-fits w (bf-piece w) (bf-rot w) (bf-px w) (+ (bf-py w) d 1)) do (setq d (+ d 1)))
    d))

(defun bf-hard-drop (w)
  (let ((d (%bf-drop-distance w)))
    (setf (bf-py w) (+ (bf-py w) d) (bf-score w) (+ (bf-score w) (* 2 d)))
    (%bf-lock-piece w)
    t))

(defun bf-hold-piece (w)
  "Put the falling piece aside and take the one held before (once per piece)."
  (unless (bf-held w)
    (let ((old (bf-hold w)))
      (setf (bf-hold w) (bf-piece w))
      (if old
          (%bf-spawn w old)
          (progn (%bf-spawn w (bf-next w)) (setf (bf-next w) (%bf-from-bag w))))
      (setf (bf-held w) t)
      (game-changed w)))
  t)

(defun %bf-lock-piece (w)
  (dolist (c (%bf-cells (bf-piece w) (bf-rot w)))
    (let ((x (+ (bf-px w) (car c))) (y (+ (bf-py w) (cdr c))))
      (if (>= y 0)
          (setf (aref (bf-well w) (+ (* y +bf-width+) x)) (+ 1 (bf-piece w)))
          (setf (bf-state w) :over))))                ; locked above the top: the well is full
  (when (eq (bf-state w) :over)
    (setq *bf-high-score* (max *bf-high-score* (bf-score w)))
    (game-changed w)
    (return-from %bf-lock-piece nil))
  (let ((full (loop for y from 0 below +bf-height+
                    when (loop for x from 0 below +bf-width+ always (/= 0 (%bf-cell w x y))) collect y)))
    (if full
        (setf (bf-clearing w) full (bf-flash w) 0 (bf-state w) :clearing)
        (%bf-next-piece w)))
  (game-changed w))

(defun %bf-next-piece (w)
  (%bf-spawn w (bf-next w))
  (setf (bf-next w) (%bf-from-bag w)))

(defun %bf-remove-rows (w)
  (let* ((rows (bf-clearing w)) (n (length rows)) (old (bf-well w))
         (new (make-array (* +bf-width+ +bf-height+) :initial-element 0)) (dst (- +bf-height+ 1)))
    (loop for y from (- +bf-height+ 1) downto 0
          do (unless (member y rows)
               (dotimes (x +bf-width+) (setf (aref new (+ (* dst +bf-width+) x)) (aref old (+ (* y +bf-width+) x))))
               (setq dst (- dst 1))))
    (setf (bf-well w) new (bf-clearing w) nil
          (bf-score w) (+ (bf-score w) (* (bf-level w) (nth (min n 4) '(0 100 300 500 800))))
          (bf-lines w) (+ (bf-lines w) n)
          (bf-level w) (+ 1 (floor (bf-lines w) 10))
          (bf-state w) :play)
    (%bf-next-piece w)))

(defmethod game-interval ((w blockfall))
  (and (member (bf-state w) '(:play :clearing)) +bf-tick+))

(defmethod game-tick ((w blockfall))
  (case (bf-state w)
    (:clearing
     (setf (bf-flash w) (+ 1 (bf-flash w)))
     (when (>= (bf-flash w) 12) (%bf-remove-rows w))
     t)
    (:play
     (cond ((%bf-grounded w)
            (setf (bf-lock w) (+ 1 (bf-lock w)))
            (when (>= (bf-lock w) 20) (%bf-lock-piece w) t))
           (t (setf (bf-lock w) 0 (bf-fall w) (+ 1 (bf-fall w)))
              (when (>= (bf-fall w) (%bf-gravity w))
                (setf (bf-fall w) 0 (bf-py w) (+ 1 (bf-py w)))
                t))))
    (t nil)))

(defun bf-toggle-pause (w)
  (case (bf-state w)
    (:play (setf (bf-state w) :paused))
    (:paused (setf (bf-state w) :play)))
  (game-changed w)
  t)

(defmethod game-key ((w blockfall) key)
  (let ((c (key-code key)) (ch (%key-char key)) (st (bf-state w)))
    (cond ((eql ch #\n) (bf-new-game w) t)
          ((or (eql ch #\p) (eq c :escape)) (bf-toggle-pause w))
          ((eq st :paused) (when (or (eql ch #\Space) (eq c :return)) (bf-toggle-pause w)))
          ((not (eq st :play)) (and (eq st :over) (eq c :return) (progn (bf-new-game w) t)))
          ((eq c :left) (bf-shift w -1) t)
          ((eq c :right) (bf-shift w 1) t)
          ((eq c :down) (bf-soft-drop w))
          ((or (eq c :up) (eql ch #\x) (eql ch #\k)) (bf-turn w 1) t)
          ((eql ch #\z) (bf-turn w -1) t)
          ((eql ch #\Space) (bf-hard-drop w))
          ((eql ch #\c) (bf-hold-piece w))
          ((eql ch #\h) (bf-shift w -1) t)
          ((eql ch #\l) (bf-shift w 1) t)
          ((eql ch #\j) (bf-soft-drop w))
          (t nil))))

;; the mouse: click left or right of the piece to move it, on it to turn it; the right button drops it, the
;; wheel brings it down a row at a time
(defun %bf-geometry (img cols rows)
  "Block size in pixels and the well's top left corner (inside its wall) on the well image."
  (let* ((b (max 1 (min (floor (image-width img) (+ cols 2)) (floor (image-height img) (+ rows 2)))))
         (x0 (floor (- (image-width img) (* b cols)) 2)) (y0 (floor (- (image-height img) (* b rows)) 2)))
    (values b x0 y0)))

(defmethod game-click ((w blockfall) id px py kind button)
  (when (and (eq id :well) (eq kind :press))
    (case (bf-state w)
      (:over (bf-new-game w))
      (:paused (bf-toggle-pause w))
      (:play
       (if (= button 2)
           (bf-hard-drop w)
           (multiple-value-bind (b x0) (%bf-geometry (game-view-image w :well) +bf-width+ +bf-height+)
             (declare (ignore py))
             (let* ((col (floor (- px x0) b)) (xs (mapcar (lambda (c) (+ (bf-px w) (car c))) (%bf-cells (bf-piece w) (bf-rot w)))))
               (cond ((< col (reduce #'min xs)) (bf-shift w -1))
                     ((> col (reduce #'max xs)) (bf-shift w 1))
                     (t (bf-turn w 1)))))))))
  t)

(defmethod window-scroll-by ((w blockfall) n)
  (when (and (< n 0) (eq (bf-state w) :play)) (bf-soft-drop w)))

(defmethod game-hover ((w blockfall) id px py)
  (declare (ignore px py))
  (when (eq id :well)
    (case (bf-state w)
      (:play "L: move towards the click, or turn when on the piece   R: drop   Wheel: down")
      (:paused "L: resume")
      (:over "L: new game"))))

(defmethod game-action ((w blockfall) action)
  (case action
    (:new (bf-new-game w))
    (:pause (bf-toggle-pause w))
    (:hold (when (eq (bf-state w) :play) (bf-hold-piece w)))))

(defmethod game-help ((w blockfall))
  "Arrows move/turn  Space drop  Z/X turn  C hold  P pause  N new")

(defmethod game-layout ((w blockfall) iw ih)
  ;; the well (with its wall) on the left, the next and held pieces to its right, text beside them
  (let* ((asp (%cell-aspect)) (rows (min ih 22))
         (cols (max 4 (round (* rows asp 12) 22)))
         (cols (min cols (max 4 (- iw 22))))
         (rows (if (< cols (round (* rows asp 12) 22)) (max 4 (round (* cols 22) (* asp 12))) rows))
         (prow (max 2 (round rows 6))) (pcols (max 4 (round (* prow asp 5) 3)))
         (px (+ cols 2)))
    (list (list :well 0 0 cols rows)
          (list :next px 1 pcols prow)
          (list :hold px (+ prow 3) pcols prow))))

(defun %bf-block (img x y b color &optional ghost)
  (cond (ghost (when (>= b 4) (%frame-rect img x y b b (%shade color 0.75) (max 1 (floor b 8)))))
        ((< b 6) (image-fill-rect img x y b b color))
        (t (let ((e (max 1 (floor b 7))))
             (image-fill-rect img x y b b (%shade color 0.72))                           ; shadow: bottom, right
             (image-fill-rect img x y (- b e) (- b e) (%shade color 1.45))               ; light: top, left
             (image-fill-rect img (+ x e) (+ y e) (- b e e) (- b e e) color)))))

(defun %bf-draw-preview (img piece)
  (let ((pw (image-width img)) (ph (image-height img)))
    (image-fill-rect img 0 0 pw ph (rgb 26 28 44))
    (when piece
      (let* ((cells (%bf-cells piece 0))
             (minx (reduce #'min (mapcar #'car cells))) (maxx (reduce #'max (mapcar #'car cells)))
             (miny (reduce #'min (mapcar #'cdr cells))) (maxy (reduce #'max (mapcar #'cdr cells)))
             (b (max 1 (min (floor pw 5) (floor ph 3))))
             (x0 (floor (- pw (* b (+ 1 (- maxx minx)))) 2)) (y0 (floor (- ph (* b (+ 1 (- maxy miny)))) 2)))
        (dolist (c cells)
          (%bf-block img (+ x0 (* b (- (car c) minx))) (+ y0 (* b (- (cdr c) miny))) b (aref *bf-colors* (+ 1 piece))))))))

(defmethod game-render ((w blockfall) id img)
  (case id
    (:next (%bf-draw-preview img (bf-next w)))
    (:hold (%bf-draw-preview img (bf-hold w)))
    (:well
     (multiple-value-bind (b x0 y0) (%bf-geometry img +bf-width+ +bf-height+)
       (let ((pw (image-width img)) (ph (image-height img)) (bw (* b +bf-width+)) (bh (* b +bf-height+)))
         (image-fill-rect img 0 0 pw ph (rgb 60 64 92))                                  ; the wall
         (image-fill-rect img x0 y0 bw bh (aref *bf-colors* 0))
         (when (>= b 6)                                                                   ; faint grid
           (dotimes (i +bf-width+) (image-fill-rect img (+ x0 (* i b)) y0 1 bh (rgb 22 24 40)))
           (dotimes (j +bf-height+) (image-fill-rect img x0 (+ y0 (* j b)) bw 1 (rgb 22 24 40))))
         (let ((flash (and (eq (bf-state w) :clearing) (= 0 (mod (floor (bf-flash w) 3) 2)))))
           (dotimes (y +bf-height+)
             (dotimes (x +bf-width+)
               (let ((v (%bf-cell w x y)))
                 (when (/= v 0)
                   (%bf-block img (+ x0 (* x b)) (+ y0 (* y b)) b
                              (if (and flash (member y (bf-clearing w))) (rgb 255 255 255) (aref *bf-colors* v))))))))
         (when (member (bf-state w) '(:play :paused))
           (let ((color (aref *bf-colors* (+ 1 (bf-piece w)))) (d (%bf-drop-distance w)))
             (dolist (c (%bf-cells (bf-piece w) (bf-rot w)))            ; where it will land, then the piece
               (let ((y (+ (bf-py w) (cdr c) d)))
                 (when (and (> d 0) (>= y 0)) (%bf-block img (+ x0 (* b (+ (bf-px w) (car c)))) (+ y0 (* b y)) b color t))))
             (dolist (c (%bf-cells (bf-piece w) (bf-rot w)))
               (let ((y (+ (bf-py w) (cdr c))))
                 (when (>= y 0) (%bf-block img (+ x0 (* b (+ (bf-px w) (car c)))) (+ y0 (* b y)) b color))))))
         (when (member (bf-state w) '(:paused :over))                  ; dim the well
           (dotimes (y bh)
             (when (= 0 (mod y 2)) (image-fill-rect img x0 (+ y0 y) bw 1 (rgb 0 0 0))))))))))

(defmethod game-draw-text ((w blockfall) screen ix iy iw ih)
  (declare (ignore ih))
  (let* ((next (find :next (game-layout-cache w) :key #'car)) (hold (find :hold (game-layout-cache w) :key #'car))
         (tx (+ (nth 1 next) (nth 3 next) 2)) (limit (+ ix iw)) (fg (tc :fg)) (bg (tc :bg)) (row 0))
    (game-text screen (+ iy (nth 2 next) -1) (+ ix (nth 1 next)) "Next" fg bg +bold+ limit)
    (game-text screen (+ iy (nth 2 hold) -1) (+ ix (nth 1 hold)) "Hold" fg bg +bold+ limit)
    (flet ((line (label value &optional (attr 0))
             (game-text screen (+ iy row) (+ ix tx) (format nil "~7A~A" label value) fg bg attr limit)
             (setq row (+ row 1))))
      (game-text screen (+ iy row) (+ ix tx) "BLOCKFALL" fg bg +bold+ limit)
      (setq row 2)
      (line "Score" (bf-score w) +bold+)
      (line "Lines" (bf-lines w))
      (line "Level" (bf-level w))
      (line "Best" (max *bf-high-score* (bf-score w)))
      (setq row (+ row 1))
      (let ((msg (case (bf-state w) (:paused "Paused") (:over "Game over") (t nil))))
        (when msg (game-text screen (+ iy row) (+ ix tx) msg fg bg (logior +bold+ +reverse+) limit)))
      (setq row (+ row 2))
      (let ((col (game-button w screen ix iy row tx "New" :new limit)))
        (game-button w screen ix iy row col (if (eq (bf-state w) :paused) "Resume" "Pause") :pause limit))
      (game-button w screen ix iy (+ row 1) tx "Hold" :hold limit))))

(define-game :blockfall "Blockfall" 'blockfall "falling blocks: fill rows to clear them")

;;; ---- Minichess: the engine ------------------------------------------------------------------------------------
;;; Gardner's minichess: a 5x5 board, with each side's king, queen, bishop, knight, rook and five pawns.  No
;;; castling, no en passant, pawns move one square and promote (to a queen) on the last rank.  Stalemate is a draw.
;;;
;;; A position is a simple vector: squares 0..24 (row 0 is rank 5, Black's side; square = row * 5 + column) hold
;;; pieces as numbers, positive for White and negative for Black; 25 and 26 hold the White and Black kings' squares.
;;; A move is from + 32 * to, plus 1024 when a pawn promotes.  The search is negamax with alpha-beta pruning,
;;; quiescence on captures and iterative deepening against the clock.

(defconstant +mc-pawn+ 1) (defconstant +mc-knight+ 2) (defconstant +mc-bishop+ 3)
(defconstant +mc-rook+ 4) (defconstant +mc-queen+ 5) (defconstant +mc-king+ 6)
(defconstant +mc-mate+ 100000)
(defconstant +mc-inf+ 1000000)

(defparameter *mc-values* (vector 0 100 300 320 500 900 0))

(defun %mc-steps (square steps)
  (let ((r (floor square 5)) (c (mod square 5)) (l nil))
    (dolist (d steps (nreverse l))
      (let ((nr (+ r (car d))) (nc (+ c (cdr d))))
        (when (and (<= 0 nr 4) (<= 0 nc 4)) (setq l (cons (+ (* nr 5) nc) l)))))))

(defun %mc-rays (square dirs)
  (let ((r (floor square 5)) (c (mod square 5)) (rays nil))
    (dolist (d dirs (nreverse rays))
      (let ((ray nil) (nr (+ r (car d))) (nc (+ c (cdr d))))
        (loop while (and (<= 0 nr 4) (<= 0 nc 4))
              do (setq ray (cons (+ (* nr 5) nc) ray) nr (+ nr (car d)) nc (+ nc (cdr d))))
        (when ray (setq rays (cons (nreverse ray) rays)))))))

(defun %mc-table (fn)
  (let ((v (make-array 25))) (dotimes (square 25) (setf (svref v square) (funcall fn square))) v))

(defparameter *mc-knight-moves* (%mc-table (lambda (square) (%mc-steps square '((-2 . -1) (-2 . 1) (-1 . -2) (-1 . 2) (1 . -2) (1 . 2) (2 . -1) (2 . 1))))))
(defparameter *mc-king-moves* (%mc-table (lambda (square) (%mc-steps square '((-1 . -1) (-1 . 0) (-1 . 1) (0 . -1) (0 . 1) (1 . -1) (1 . 0) (1 . 1))))))
(defparameter *mc-orthogonal* (%mc-table (lambda (square) (%mc-rays square '((-1 . 0) (1 . 0) (0 . -1) (0 . 1))))))
(defparameter *mc-diagonal* (%mc-table (lambda (square) (%mc-rays square '((-1 . -1) (-1 . 1) (1 . -1) (1 . 1))))))

(defun mc-initial-position ()
  "The starting position of Gardner's minichess (White to move)."
  (let ((b (make-array 27 :initial-element 0)) (back (list +mc-rook+ +mc-knight+ +mc-bishop+ +mc-queen+ +mc-king+)))
    (dotimes (c 5)
      (setf (svref b c) (- (nth c back)) (svref b (+ 5 c)) (- +mc-pawn+)
            (svref b (+ 15 c)) +mc-pawn+ (svref b (+ 20 c)) (nth c back)))
    (setf (svref b 25) 24 (svref b 26) 4)
    b))

(defun %mc-attacked-p (b square s)
  "True if side S (1 White, -1 Black) attacks square SQUARE."
  (let ((r (floor square 5)) (c (mod square 5)))
    (or (dolist (x (svref *mc-knight-moves* square) nil) (when (= (svref b x) (* s +mc-knight+)) (return t)))
        (dolist (x (svref *mc-king-moves* square) nil) (when (= (svref b x) (* s +mc-king+)) (return t)))
        (dolist (ray (svref *mc-orthogonal* square) nil)
          (when (dolist (x ray nil)
                  (let ((p (svref b x)))
                    (unless (= p 0) (return (or (= p (* s +mc-rook+)) (= p (* s +mc-queen+)))))))
            (return t)))
        (dolist (ray (svref *mc-diagonal* square) nil)
          (when (dolist (x ray nil)
                  (let ((p (svref b x)))
                    (unless (= p 0) (return (or (= p (* s +mc-bishop+)) (= p (* s +mc-queen+)))))))
            (return t)))
        ;; a White pawn attacks the row above it, a Black pawn the row below
        (let ((pr (+ r s)))
          (and (<= 0 pr 4)
               (or (and (> c 0) (= (svref b (+ (* pr 5) c -1)) (* s +mc-pawn+)))
                   (and (< c 4) (= (svref b (+ (* pr 5) c 1)) (* s +mc-pawn+)))))))))

(defun mc-in-check-p (b s) (%mc-attacked-p b (svref b (if (> s 0) 25 26)) (- s)))

(defun %mc-gen (b s buf captures)
  "Store side S's pseudo-legal moves in BUF; returns how many.  With CAPTURES only captures and promotions."
  (let ((n 0))
    (dotimes (square 25)
      (let* ((p (svref b square)) (kind (* p s)))
        (when (> kind 0)
          (cond ((= kind +mc-pawn+)
                 (let* ((r (floor square 5)) (c (mod square 5)) (nr (- r s)) (promo (if (or (= nr 0) (= nr 4)) 1024 0)))
                   (when (<= 0 nr 4)
                     (let ((to (+ (* nr 5) c)))
                       (when (and (= 0 (svref b to)) (or (not captures) (> promo 0)))
                         (setf (svref buf n) (+ square (* 32 to) promo) n (+ n 1))))
                     (when (> c 0)
                       (let ((to (+ (* nr 5) c -1)))
                         (when (< (* (svref b to) s) 0) (setf (svref buf n) (+ square (* 32 to) promo) n (+ n 1)))))
                     (when (< c 4)
                       (let ((to (+ (* nr 5) c 1)))
                         (when (< (* (svref b to) s) 0) (setf (svref buf n) (+ square (* 32 to) promo) n (+ n 1))))))))
                ((or (= kind +mc-knight+) (= kind +mc-king+))
                 (dolist (to (svref (if (= kind +mc-knight+) *mc-knight-moves* *mc-king-moves*) square))
                   (let ((q (* (svref b to) s)))
                     (when (if captures (< q 0) (<= q 0)) (setf (svref buf n) (+ square (* 32 to)) n (+ n 1))))))
                (t
                 (flet ((slide (rays)
                          (dolist (ray rays)
                            (dolist (to ray)
                              (let ((q (* (svref b to) s)))
                                (cond ((= q 0) (unless captures (setf (svref buf n) (+ square (* 32 to)) n (+ n 1))))
                                      ((< q 0) (setf (svref buf n) (+ square (* 32 to)) n (+ n 1)) (return))
                                      (t (return))))))))
                   (unless (= kind +mc-bishop+) (slide (svref *mc-orthogonal* square)))
                   (unless (= kind +mc-rook+) (slide (svref *mc-diagonal* square)))))))))
    n))

(defun mc-move-from (m) (logand m 31))
(defun mc-move-to (m) (logand (ash m -5) 31))
(defun mc-move-promotes-p (m) (>= m 1024))

(defun %mc-make (b m s)
  "Make move M for side S on B; returns the piece captured (0 for none)."
  (let* ((from (logand m 31)) (to (logand (ash m -5) 31)) (p (svref b from)) (cap (svref b to)))
    (setf (svref b to) (if (>= m 1024) (* s +mc-queen+) p) (svref b from) 0)
    (when (= (* p s) +mc-king+) (setf (svref b (if (> s 0) 25 26)) to))
    cap))

(defun %mc-unmake (b m s cap)
  (let* ((from (logand m 31)) (to (logand (ash m -5) 31)) (p (if (>= m 1024) (* s +mc-pawn+) (svref b to))))
    (setf (svref b from) p (svref b to) cap)
    (when (= (* p s) +mc-king+) (setf (svref b (if (> s 0) 25 26)) from))))

(defun mc-legal-moves (b s)
  "Side S's legal moves in position B, as a list."
  (let ((buf (make-array 128)) (l nil))
    (dotimes (i (%mc-gen b s buf nil) (nreverse l))
      (let* ((m (svref buf i)) (cap (%mc-make b m s)))
        (unless (mc-in-check-p b s) (setq l (cons m l)))
        (%mc-unmake b m s cap)))))

(defun mc-make-move (b m s)
  "A new position: B after side S plays M."
  (let ((nb (copy-seq b))) (%mc-make nb m s) nb))

(defun mc-evaluate (b s)
  "The position's value for side S: material, advanced pawns and centralized pieces."
  (let ((v 0))
    (dotimes (square 25)
      (let ((p (svref b square)))
        (unless (= p 0)
          (let* ((kind (abs p)) (r (floor square 5)) (c (mod square 5))
                 (centre (- 4 (+ (abs (- r 2)) (abs (- c 2)))))
                 (x (+ (svref *mc-values* kind)
                       (cond ((= kind +mc-pawn+) (* 12 (if (> p 0) (- 3 r) (- r 1))))
                             ((or (= kind +mc-knight+) (= kind +mc-bishop+)) (* 6 centre))
                             ((= kind +mc-queen+) (* 2 centre))
                             (t 0)))))
            (setq v (if (> p 0) (+ v x) (- v x)))))))
    (* v s)))

(defvar *mc-nodes* 0)
(defvar *mc-depth* 0 "The depth the last timed search completed.")
(defvar *mc-deadline* nil "Internal real time at which the search gives up, or NIL.")
(defparameter *mc-move-bufs* (let ((v (make-array 64))) (dotimes (i 64) (setf (svref v i) (make-array 128))) v))
(defparameter *mc-score-bufs* (let ((v (make-array 64))) (dotimes (i 64) (setf (svref v i) (make-array 128))) v))

(defun %mc-tick ()
  (setq *mc-nodes* (+ 1 *mc-nodes*))
  (when (and *mc-deadline* (= 0 (logand *mc-nodes* 255)) (> (get-internal-real-time) *mc-deadline*))
    (throw 'mc-timeout nil)))

(defun %mc-order (b buf scores n)
  "Score the moves for ordering: promotions, then captures of valuable pieces by cheap ones."
  (dotimes (i n)
    (let* ((m (svref buf i)) (victim (abs (svref b (logand (ash m -5) 31)))) (attacker (abs (svref b (logand m 31)))))
      (setf (svref scores i) (+ (if (>= m 1024) 2000 0) (if (> victim 0) (- (* 10 (svref *mc-values* victim)) attacker) 0))))))

(defun %mc-pick (buf scores i n)
  "Swap the best-scored of moves I..N-1 into place I and return it."
  (let ((best i))
    (loop for j from (+ i 1) below n do (when (> (svref scores j) (svref scores best)) (setq best j)))
    (rotatef (svref buf i) (svref buf best))
    (rotatef (svref scores i) (svref scores best))
    (svref buf i)))

(defun %mc-quiesce (b s alpha beta ply qdepth)
  (%mc-tick)
  (let ((stand (mc-evaluate b s)))
    (if (or (>= stand beta) (= qdepth 0) (>= ply 60))
        stand
        (let* ((alpha (max alpha stand)) (buf (svref *mc-move-bufs* ply)) (scores (svref *mc-score-bufs* ply))
               (n (%mc-gen b s buf t)))
          (%mc-order b buf scores n)
          (dotimes (i n alpha)
            (let* ((m (%mc-pick buf scores i n)) (cap (%mc-make b m s)))
              (if (mc-in-check-p b s)
                  (%mc-unmake b m s cap)
                  (let ((v (- (%mc-quiesce b (- s) (- beta) (- alpha) (+ ply 1) (- qdepth 1)))))
                    (%mc-unmake b m s cap)
                    (when (>= v beta) (return v))
                    (when (> v alpha) (setq alpha v))))))))))

(defun %mc-search (b s depth alpha beta ply)
  (if (<= depth 0)
      (%mc-quiesce b s alpha beta ply 6)
      (let* ((buf (svref *mc-move-bufs* ply)) (scores (svref *mc-score-bufs* ply))
             (n (%mc-gen b s buf nil)) (legal 0) (best (- +mc-inf+)))
        (%mc-tick)
        (%mc-order b buf scores n)
        (dotimes (i n)
          (let* ((m (%mc-pick buf scores i n)) (cap (%mc-make b m s)))
            (if (mc-in-check-p b s)
                (%mc-unmake b m s cap)
                (let ((v (- (%mc-search b (- s) (- depth 1) (- beta) (- (max alpha best)) (+ ply 1)))))
                  (%mc-unmake b m s cap)
                  (setq legal (+ legal 1))
                  (when (> v best) (setq best v))
                  (when (>= best beta) (return))))))
        (cond ((> legal 0) best)
              ((mc-in-check-p b s) (- ply +mc-mate+))          ; checkmated: sooner is worse
              (t 0)))))                                         ; stalemate

(defparameter *mc-levels*
  ;; name, search depth, milliseconds allowed (iterative deepening up to the depth), random margin
  '((1 "Beginner" 1 nil 120) (2 "Casual" 2 nil 30) (3 "Club" 6 1200 0) (4 "Strong" 10 4000 0)))

(defun mc-level-name (level) (cadr (assoc level *mc-levels*)))

(defun %mc-root-scores (b s moves depth alpha)
  "Each root move's score at DEPTH, best first, as (score . move); searched with a window above ALPHA."
  (let ((l nil))
    (dolist (m moves)
      (let* ((cap (%mc-make b m s))
             (v (- (%mc-search b (- s) (- depth 1) (- +mc-inf+) (- alpha) 1))))
        (%mc-unmake b m s cap)
        (setq l (cons (cons v m) l))))
    (stable-sort (nreverse l) #'> :key #'car)))

(defun mc-best-move (b s &optional (level 3))
  "The move the computer chooses for side S in position B at LEVEL (1-4), or NIL if S has none.  Second value: its
score for S in centipawns."
  (let ((moves (mc-legal-moves (copy-seq b) s)) (b (copy-seq b)))
    (when moves
      ;; shuffle, so that equal moves are chosen at random
      (let ((v (coerce moves 'vector)))
        (loop for i from (- (length v) 1) downto 1 do (let ((j (random (+ i 1)))) (rotatef (aref v i) (aref v j))))
        (setq moves (coerce v 'list)))
      (destructuring-bind (lv name depth ms margin) (or (assoc level *mc-levels*) (assoc 3 *mc-levels*))
        (declare (ignore lv name))
        (let ((*mc-nodes* 0))
          (if (null ms)
              ;; fixed depth, every root move scored exactly; pick among those near the best
              (let* ((*mc-deadline* nil) (scored (%mc-root-scores b s moves depth (- +mc-inf+)))
                     (top (caar scored))
                     (near (remove-if (lambda (e) (< (car e) (- top margin))) scored)))
                (let ((pick (nth (random (length near)) near))) (values (cdr pick) (car pick))))
              ;; iterative deepening: each iteration tries the previous best first; an unfinished one is discarded
              (let ((*mc-deadline* (+ (get-internal-real-time) (floor (* ms internal-time-units-per-second) 1000)))
                    (best (car moves)) (best-score 0))
                (catch 'mc-timeout
                  (loop for d from 1 to depth
                        do (let ((alpha (- +mc-inf+)) (it-best nil))
                             (dolist (m moves)
                               (let* ((cap (%mc-make b m s))
                                      (v (- (%mc-search b (- s) (- d 1) (- +mc-inf+) (- alpha) 1))))
                                 (%mc-unmake b m s cap)
                                 (when (or (null it-best) (> v alpha)) (setq alpha v it-best m))))
                             (setq best it-best best-score alpha *mc-depth* d
                                   moves (cons best (remove best moves)))
                             (when (> (abs best-score) (- +mc-mate+ 100)) (return)))))
                (values best best-score))))))))

(defun %mc-square-name (square) (format nil "~C~D" (code-char (+ 97 (mod square 5))) (- 5 (floor square 5))))

(defun mc-move-name (b m s)
  "Move M of side S in position B in long algebraic notation: Nb1-c3, c2xd3, b4-b5=Q, with + or # after it."
  (let* ((from (mc-move-from m)) (to (mc-move-to m)) (kind (abs (svref b from)))
         (after (mc-make-move b m s))
         (check (mc-in-check-p after (- s))))
    (format nil "~A~A~A~A~A~A"
            (if (= kind +mc-pawn+) "" (char " PNBRQK" kind)) (%mc-square-name from) (if (= 0 (svref b to)) "-" "x") (%mc-square-name to)
            (if (mc-move-promotes-p m) "=Q" "")
            (cond ((not check) "") ((mc-legal-moves after (- s)) "+") (t "#")))))

;;; ---- Minichess: drawing the pieces ----------------------------------------------------------------------------
;;; Each piece is a list of parts in a unit square (y downwards), drawn in order, each filled and outlined, so later
;;; parts sit on earlier ones.  Parts: (:poly x y x y ...), (:disc cx cy r), and (:mark x0 y0 x1 y1), a detail line
;;; in the outline colour.

(defparameter *mc-base* '(:poly 0.2 0.9 0.8 0.9 0.78 0.79 0.22 0.79))

(defparameter *mc-piece-shapes*
  (list
   (cons +mc-pawn+
         '((:poly 0.24 0.9 0.76 0.9 0.72 0.8 0.28 0.8)
           (:poly 0.33 0.81 0.67 0.81 0.58 0.54 0.42 0.54)
           (:poly 0.35 0.56 0.65 0.56 0.62 0.49 0.38 0.49)
           (:disc 0.5 0.37 0.13)))
   (cons +mc-rook+
         (list *mc-base*
               '(:poly 0.3 0.8 0.7 0.8 0.65 0.42 0.35 0.42)
               '(:poly 0.27 0.44 0.73 0.44 0.73 0.17 0.64 0.17 0.64 0.26 0.55 0.26 0.55 0.17
                 0.45 0.17 0.45 0.26 0.36 0.26 0.36 0.17 0.27 0.17)
               '(:mark 0.35 0.44 0.65 0.44)))
   (cons +mc-knight+
         (list *mc-base*
               '(:poly 0.28 0.8 0.75 0.8 0.75 0.58 0.71 0.4 0.63 0.26 0.55 0.2 0.53 0.1 0.46 0.18 0.38 0.21
                 0.27 0.33 0.18 0.47 0.22 0.55 0.3 0.55 0.42 0.47 0.37 0.6 0.29 0.7)
               '(:mark 0.4 0.31 0.43 0.31)
               '(:mark 0.25 0.5 0.28 0.48)))
   (cons +mc-bishop+
         (list *mc-base*
               '(:poly 0.33 0.8 0.67 0.8 0.59 0.57 0.41 0.57)
               '(:poly 0.35 0.6 0.65 0.6 0.65 0.53 0.35 0.53)
               '(:poly 0.5 0.15 0.6 0.24 0.66 0.36 0.64 0.46 0.58 0.54 0.42 0.54 0.36 0.46 0.34 0.36 0.4 0.24)
               '(:disc 0.5 0.12 0.05)
               '(:mark 0.56 0.28 0.47 0.39)))
   (cons +mc-queen+
         (list *mc-base*
               '(:poly 0.31 0.8 0.69 0.8 0.62 0.57 0.38 0.57)
               '(:poly 0.28 0.6 0.72 0.6 0.81 0.3 0.66 0.45 0.64 0.24 0.56 0.43 0.5 0.19 0.44 0.43 0.36 0.24
                 0.34 0.45 0.19 0.3)
               '(:disc 0.19 0.27 0.045) '(:disc 0.36 0.21 0.045) '(:disc 0.5 0.16 0.045)
               '(:disc 0.64 0.21 0.045) '(:disc 0.81 0.27 0.045)))
   (cons +mc-king+
         (list *mc-base*
               '(:poly 0.31 0.8 0.69 0.8 0.63 0.54 0.37 0.54)
               '(:poly 0.29 0.57 0.71 0.57 0.76 0.4 0.64 0.33 0.5 0.38 0.36 0.33 0.24 0.4)
               '(:poly 0.46 0.1 0.54 0.1 0.54 0.17 0.6 0.17 0.6 0.24 0.54 0.24 0.54 0.36 0.46 0.36 0.46 0.24
                 0.4 0.24 0.4 0.17 0.46 0.17)))))

(defun %mc-points (coords x0 y0 size)
  (let ((l nil))
    (loop while coords
          do (setq l (cons (cons (+ x0 (* size (car coords))) (+ y0 (* size (cadr coords)))) l) coords (cddr coords)))
    (nreverse l)))

(defun mc-draw-piece (img piece x0 y0 size)
  "Draw PIECE (a number as in positions) in the SIZE x SIZE pixel square at X0, Y0."
  (let* ((white (> piece 0))
         (fill (if white (rgb 250 246 234) (rgb 48 46 52)))
         (line (if white (rgb 34 30 30) (rgb 12 12 12)))
         (mark (if white (rgb 34 30 30) (rgb 220 214 200)))
         (thick (max 1 (/ size 26.0))))
    (dolist (part (cdr (assoc (abs piece) *mc-piece-shapes*)))
      (case (car part)
        (:poly (let ((pts (%mc-points (cdr part) x0 y0 size)))
                 (image-fill-polygon img pts fill)
                 (image-polyline img (append pts (list (car pts))) line thick)))
        (:disc (destructuring-bind (cx cy r) (cdr part)
                 (image-disc img (+ x0 (* size cx)) (+ y0 (* size cy)) (+ (* size r) thick) line)
                 (image-disc img (+ x0 (* size cx)) (+ y0 (* size cy)) (* size r) fill)))
        (:mark (destructuring-bind (ax ay bx by) (cdr part)
                 (image-line img (+ x0 (* size ax)) (+ y0 (* size ay)) (+ x0 (* size bx)) (+ y0 (* size by)) mark thick)))))))

;;; ---- Minichess: the game window -------------------------------------------------------------------------------

(defclass minichess (game-window)
  ((board :accessor mc-board) (turn :initform 1 :accessor mc-turn)
   (human :initform 1 :accessor mc-human) (level :initform 2 :accessor mc-level)
   (history :initform nil :accessor mc-history)        ; (board turn moves last positions), before each move
   (moves :initform nil :accessor mc-moves)            ; move names, newest first
   (positions :initform nil :accessor mc-positions)    ; positions so far, for repetitions
   (sel :initform nil :accessor mc-sel) (targets :initform nil :accessor mc-targets)
   (cursor-square :initform 17 :accessor mc-cursor) (show-cursor :initform nil :accessor mc-show-cursor)
   (last :initform nil :accessor mc-last) (hint :initform nil :accessor mc-hint)
   (state :initform :play :accessor mc-state)          ; :play :think :hint :over
   (think :initform 0 :accessor mc-think)
   (result :initform nil :accessor mc-result)
   (message :initform nil :accessor mc-message)))

(defmethod initialize-instance :after ((w minichess) &rest args)
  (declare (ignore args))
  (mc-new-game w))

(defmethod game-size ((w minichess)) (values 76 26))

(defun %mc-position-key (b s) (format nil "~{~D~^,~}/~D" (coerce (subseq b 0 25) 'list) s))

(defun mc-new-game (w &optional (human (mc-human w)))
  (setf (mc-board w) (mc-initial-position) (mc-turn w) 1 (mc-human w) human
        (mc-history w) nil (mc-moves w) nil (mc-positions w) (list (%mc-position-key (mc-initial-position) 1))
        (mc-sel w) nil (mc-targets w) nil (mc-last w) nil (mc-hint w) nil (mc-result w) nil (mc-message w) nil
        (mc-cursor w) (if (> human 0) 17 7) (mc-state w) :play)
  (%mc-start-turn w)
  (game-changed w))

(defun %mc-flipped (w) (< (mc-human w) 0))
(defun %mc-square-at (w drow dcol)
  "The square shown at display row DROW, column DCOL."
  (if (%mc-flipped w) (+ (* (- 4 drow) 5) (- 4 dcol)) (+ (* drow 5) dcol)))
(defun %mc-display-pos (w square)
  "Display row and column of square SQUARE."
  (let ((r (floor square 5)) (c (mod square 5)))
    (if (%mc-flipped w) (values (- 4 r) (- 4 c)) (values r c))))

(defun %mc-start-turn (w)
  "Look at the position for the side to move: the game may be over; otherwise the computer may have to think."
  (let* ((b (mc-board w)) (s (mc-turn w)) (moves (mc-legal-moves (copy-seq b) s))
         (pieces (loop for square below 25 unless (= 0 (svref b square)) count t)))
    (cond ((null moves)
           (setf (mc-state w) :over
                 (mc-result w) (cond ((not (mc-in-check-p b s)) "Stalemate: a draw.")
                                     ((= s (mc-human w)) "Checkmate: the computer wins.")
                                     (t "Checkmate: you win!"))))
          ((= pieces 2) (setf (mc-state w) :over (mc-result w) "Only the kings are left: a draw."))
          ((>= (count (car (mc-positions w)) (mc-positions w) :test #'string=) 3)
           (setf (mc-state w) :over (mc-result w) "The same position three times: a draw."))
          ((/= s (mc-human w)) (setf (mc-state w) :think (mc-think w) 0))
          (t (setf (mc-state w) :play)))))

(defun mc-play (w m)
  "Play move M for the side to move."
  (let* ((b (mc-board w)) (s (mc-turn w)) (name (mc-move-name b m s)))
    (setf (mc-history w) (cons (list b s (mc-moves w) (mc-last w) (mc-positions w)) (mc-history w)))
    (setf (mc-board w) (mc-make-move b m s) (mc-turn w) (- s) (mc-moves w) (cons name (mc-moves w))
          (mc-last w) m (mc-hint w) nil (mc-sel w) nil (mc-targets w) nil (mc-message w) nil)
    (setf (mc-positions w) (cons (%mc-position-key (mc-board w) (mc-turn w)) (mc-positions w)))
    (%mc-start-turn w)
    (game-changed w)))

(defun mc-undo (w)
  "Take back moves until it is the player's turn again."
  (when (and (mc-history w) (not (member (mc-state w) '(:think :hint))))
    (loop (destructuring-bind (b s moves last positions) (pop (mc-history w))
            (setf (mc-board w) b (mc-turn w) s (mc-moves w) moves (mc-last w) last (mc-positions w) positions))
          (when (or (= (mc-turn w) (mc-human w)) (null (mc-history w))) (return)))
    (setf (mc-sel w) nil (mc-targets w) nil (mc-hint w) nil (mc-result w) nil (mc-message w) nil)
    (%mc-start-turn w)
    (game-changed w)))

(defun mc-ask-hint (w)
  (when (eq (mc-state w) :play) (setf (mc-state w) :hint (mc-think w) 0 (mc-sel w) nil (mc-targets w) nil) (game-changed w)))

(defun mc-set-level (w level)
  (setf (mc-level w) (max 1 (min 4 level)) (mc-message w) (format nil "Level ~D: ~A" (mc-level w) (mc-level-name (mc-level w))))
  (game-changed w))

(defmethod game-interval ((w minichess)) (and (member (mc-state w) '(:think :hint)) 20))

(defmethod game-tick ((w minichess))
  ;; the first tick only shows "thinking"; the next one thinks (the window is not redrawn while it does)
  (cond ((= 0 (mc-think w)) (setf (mc-think w) 1) t)
        ((eq (mc-state w) :hint)
         (setf (mc-hint w) (mc-best-move (mc-board w) (mc-turn w) (max 3 (mc-level w))) (mc-state w) :play)
         t)
        (t (let ((m (mc-best-move (mc-board w) (mc-turn w) (mc-level w))))
             (if m (mc-play w m) (%mc-start-turn w))
             t))))

(defun %mc-own-piece-p (w square) (> (* (svref (mc-board w) square) (mc-human w)) 0))

(defun mc-select (w square)
  "Choose SQUARE: a piece of the player's to move, or a square to move the chosen piece to.  True if a move was made."
  (when (eq (mc-state w) :play)
    (setf (mc-cursor w) square (mc-message w) nil)
    (cond ((%mc-own-piece-p w square)
           (if (eql square (mc-sel w))
               (setf (mc-sel w) nil (mc-targets w) nil)
               (setf (mc-sel w) square
                     (mc-targets w) (remove-if-not (lambda (m) (= (mc-move-from m) square)) (mc-legal-moves (copy-seq (mc-board w)) (mc-turn w)))))
           (game-changed w)
           nil)
          ((mc-sel w)
           (let ((m (find square (mc-targets w) :key #'mc-move-to)))
             (if m
                 (progn (mc-play w m) t)
                 (progn (setf (mc-sel w) nil (mc-targets w) nil (mc-message w) "That piece can't move there.")
                        (game-changed w) nil))))
          (t nil))))

(defmethod game-key ((w minichess) key)
  (let ((c (key-code key)) (ch (%key-char key)))
    (flet ((move-cursor (dr dc)
             (multiple-value-bind (r col) (%mc-display-pos w (mc-cursor w))
               (setf (mc-cursor w) (%mc-square-at w (max 0 (min 4 (+ r dr))) (max 0 (min 4 (+ col dc))))
                     (mc-show-cursor w) t))
             (game-changed w) t))
      (cond ((eq c :up) (move-cursor -1 0))
            ((eq c :down) (move-cursor 1 0))
            ((eq c :left) (move-cursor 0 -1))
            ((eq c :right) (move-cursor 0 1))
            ((or (eq c :return) (eql ch #\Space))
             (setf (mc-show-cursor w) t)
             (mc-select w (mc-cursor w)) t)
            ((eq c :escape) (setf (mc-sel w) nil (mc-targets w) nil) (game-changed w) t)
            ((eql ch #\u) (mc-undo w) t)
            ((eql ch #\h) (mc-ask-hint w) t)
            ((eql ch #\n) (mc-new-game w) t)
            ((eql ch #\w) (mc-new-game w 1) t)
            ((eql ch #\b) (mc-new-game w -1) t)
            ((and ch (char<= #\1 ch #\4)) (mc-set-level w (- (char-code ch) 48)) t)
            (t nil)))))

(defun %mc-square-pixels (img)
  "The board's square edges on its image: vectors of 6 x and 6 y positions."
  (let ((xs (make-array 6)) (ys (make-array 6)))
    (dotimes (i 6)
      (setf (svref xs i) (floor (* i (image-width img)) 5) (svref ys i) (floor (* i (image-height img)) 5)))
    (values xs ys)))

(defun %mc-square-at-pixel (w px py)
  (let ((img (game-view-image w :board)))
    (let ((dc (min 4 (floor (* 5 px) (image-width img)))) (dr (min 4 (floor (* 5 py) (image-height img)))))
      (%mc-square-at w dr dc))))

(defmethod game-click ((w minichess) id px py kind button)
  (when (and (eq id :board) (= button 0))
    (let ((square (%mc-square-at-pixel w px py)))
      (setf (mc-show-cursor w) nil)
      (cond ((eq kind :press) (mc-select w square))
            ;; dragging a piece: let go on a square it can move to
            ((and (eq kind :release) (mc-sel w) (/= square (mc-sel w)) (find square (mc-targets w) :key #'mc-move-to))
             (mc-select w square)))))
  t)

(defmethod game-hover ((w minichess) id px py)
  (when (and (eq id :board) (eq (mc-state w) :play))
    (let ((square (%mc-square-at-pixel w px py)))
      (cond ((%mc-own-piece-p w square) (if (eql square (mc-sel w)) "L: put the piece back" "L: pick up this piece (click or drag)"))
            ((find square (mc-targets w) :key #'mc-move-to) (format nil "L: move to ~A" (%mc-square-name square)))
            (t nil)))))

(defmethod game-action ((w minichess) action)
  (case action
    (:new (mc-new-game w))
    (:undo (mc-undo w))
    (:hint (mc-ask-hint w))
    (:side (mc-new-game w (- (mc-human w))))
    (t (when (integerp action) (mc-set-level w action)))))

(defmethod game-help ((w minichess))
  "Click/drag or arrows+Enter  U undo  H hint  N new  B/W side  1-4 level")

(defmethod game-layout ((w minichess) iw ih)
  ;; rank numbers in columns 0-1, the board, file letters below it, the panel to the right
  (let* ((asp (%cell-aspect)) (rows (max 5 (- ih 1)))
         (cols (round (* rows asp)))
         (room (max 10 (- iw 2 30))))
    (when (> cols room) (setq cols room rows (max 5 (min rows (floor cols asp)))))
    (list (list :board 2 0 cols rows))))

(defun %mc-tint (color light) (if light color (%shade color 0.82)))

(defmethod game-render ((w minichess) id img)
  (declare (ignore id))
  (multiple-value-bind (xs ys) (%mc-square-pixels img)
    (let* ((b (mc-board w)) (last (mc-last w)) (in-check (and (not (eq (mc-state w) :over)) (mc-in-check-p b (mc-turn w))))
           (king (svref b (if (> (mc-turn w) 0) 25 26)))
           (mated (and (eq (mc-state w) :over) (mc-in-check-p b (mc-turn w)))))
      (dotimes (dr 5)
        (dotimes (dc 5)
          (let* ((square (%mc-square-at w dr dc)) (light (= 0 (mod (+ (floor square 5) (mod square 5)) 2)))
                 (x (svref xs dc)) (y (svref ys dr)) (sw (- (svref xs (+ dc 1)) x)) (sh (- (svref ys (+ dr 1)) y))
                 (size (min sw sh)) (target (find square (mc-targets w) :key #'mc-move-to))
                 (color (cond ((eql square (mc-sel w)) (rgb 120 176 92))
                              ((and (or in-check mated) (= square king)) (rgb 226 88 72))
                              ((and target (/= 0 (svref b square))) (%mc-tint (rgb 232 140 112) light))
                              ((and last (or (= square (mc-move-from last)) (= square (mc-move-to last)))) (%mc-tint (rgb 226 214 118) light))
                              (light (rgb 238 216 182))
                              (t (rgb 176 132 96)))))
            (image-fill-rect img x y sw sh color)
            (when (and target (= 0 (svref b square)))
              (image-disc img (+ x (/ sw 2.0)) (+ y (/ sh 2.0)) (max 1.0 (* size 0.14)) (%shade color 0.68)))
            (unless (= 0 (svref b square))
              (mc-draw-piece img (svref b square) (+ x (floor (- sw size) 2)) (+ y (floor (- sh size) 2)) size))
            (when (and (mc-show-cursor w) (= square (mc-cursor w)))
              (%frame-rect img x y sw sh (rgb 40 110 240) (max 1 (floor size 14)))))))
      (let ((h (mc-hint w)))
        (when h
          (flet ((centre (square) (multiple-value-bind (dr dc) (%mc-display-pos w square)
                                (values (/ (+ (svref xs dc) (svref xs (+ dc 1))) 2.0) (/ (+ (svref ys dr) (svref ys (+ dr 1))) 2.0)))))
            (multiple-value-bind (x0 y0) (centre (mc-move-from h))
              (multiple-value-bind (x1 y1) (centre (mc-move-to h))
                (let ((size (min (- (svref xs 1) (svref xs 0)) (- (svref ys 1) (svref ys 0)))))
                  (image-line img x0 y0 x1 y1 (rgb 40 170 90) (max 1 (floor size 9)))
                  (image-disc img x1 y1 (max 1.5 (* size 0.13)) (rgb 40 170 90))))))))))
  img)

(defmethod game-draw-text ((w minichess) screen ix iy iw ih)
  (destructuring-bind (id bx by cols rows) (car (game-layout-cache w))
    (declare (ignore id))
    (let ((fg (tc :fg)) (bg (tc :bg)) (limit (+ ix iw)))
      ;; rank numbers and file letters, at the middle of each square
      (dotimes (i 5)
        (let ((square (%mc-square-at w i i)))
          (game-text screen (+ iy by (floor (* (+ i 0.5) rows) 5)) (+ ix bx -2) (format nil "~D" (- 5 (floor square 5))) fg bg +dim+ limit)
          (when (< (+ by rows) ih)
            (game-text screen (+ iy by rows) (+ ix bx (floor (* (+ i 0.5) cols) 5))
                       (string (code-char (+ 97 (mod square 5)))) fg bg +dim+ limit))))
      (let* ((tx (+ bx cols 3)) (row 0) (human (mc-human w)))
        (flet ((line (text &optional (attr 0))
                 (when (< row ih) (game-text screen (+ iy row) (+ ix tx) text fg bg attr limit))
                 (setq row (+ row 1))))
          (line "Gardner's Minichess" +bold+)
          (line (format nil "You: ~:[Black~;White~]  Level: ~A" (> human 0) (mc-level-name (mc-level w))))
          (setq row (+ row 1))
          (line (cond ((eq (mc-state w) :over) (mc-result w))
                      ((eq (mc-state w) :think) "The computer is thinking...")
                      ((eq (mc-state w) :hint) "Looking for a good move...")
                      ((mc-hint w) (format nil "Hint: ~A" (mc-move-name (mc-board w) (mc-hint w) (mc-turn w))))
                      ((mc-message w) (mc-message w))
                      ((mc-in-check-p (mc-board w) (mc-turn w)) "Check! Your move.")
                      ((mc-sel w) "Where to? Click a marked square.")
                      (t "Your move."))
                (logior +bold+ (if (eq (mc-state w) :over) +reverse+ 0)))
          (setq row (+ row 1))
          ;; the moves, in pairs; the most recent that fit
          (let* ((names (reverse (mc-moves w))) (pairs nil) (n 1))
            (loop while names
                  do (setq pairs (cons (format nil "~2D. ~10A ~A" n (car names) (or (cadr names) "")) pairs)
                           names (cddr names) n (+ n 1)))
            (let* ((room (max 0 (- ih row 5))) (shown (reverse (subseq pairs 0 (min room (length pairs))))))
              (dolist (p shown) (line p))))
          ;; buttons at the bottom of the panel
          (let ((r (max row (- ih 4))))
            (let ((col (game-button w screen ix iy r tx "New" :new limit)))
              (setq col (game-button w screen ix iy r col "Undo" :undo limit))
              (game-button w screen ix iy r col "Hint" :hint limit))
            (when (< (+ r 1) ih)
              (game-button w screen ix iy (+ r 1) tx (if (> human 0) "Play Black" "Play White") :side limit))
            (when (< (+ r 2) ih)
              (let ((col (+ tx 6)))
                (game-text screen (+ iy r 2) (+ ix tx) "Level" fg bg 0 limit)
                (dolist (lv '(1 2 3 4))
                  (setq col (game-button w screen ix iy (+ r 2) col (format nil "~D" lv) lv limit (= lv (mc-level w)))))))))))))

(define-game :minichess "Minichess" 'minichess "Gardner's 5x5 chess against the computer")

;;; ---- the command ----------------------------------------------------------------------------------------------

(define-command (games :documentation "Play a game; without a name, choose one from the menu")
    ((name word :default "menu"))
  (cond ((null *wm*)
         (format t "~&The games run in the window system (bin/neogenera --ui).  They are:~%")
         (dolist (e *games*) (format t "  ~12A ~A~%" (string-downcase (symbol-name (car e))) (cadddr e))))
        ((string-equal name "menu") (games-menu *wm*))
        ((find-game name) (open-game *wm* name))
        (t (format t "~&No game named ~A.  :games alone shows the menu of~{ ~A~^,~}.~%" name
                   (mapcar (lambda (e) (string-downcase (symbol-name (car e)))) *games*)))))
