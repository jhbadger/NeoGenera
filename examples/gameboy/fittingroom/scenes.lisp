;;;; scenes.lisp -- the places she goes to, 160 by 144 each, drawn by Lisp while the game is built.
;;;;
;;;; A place has four colours: 0 paper, which is also that of the text; 1 what is behind her; 2 another; 3 ink.  She stands in the
;;;; middle, 64 wide, and around her there is nothing but colour 1, since a tile of hers has no room for a colour of the place.

(in-package :gb-user)

(defparameter *places* nil)                     ; (name colours . canvas)
(defparameter *view* nil)
(defun dot (x y c) (when (and (<= 0 x 159) (<= 0 y 143)) (setf (aref *view* (+ x (* 160 y))) c)))
(defun area-of (c x y w h) (dotimes (j h) (dotimes (i w) (dot (+ x i) (+ y j) c))))
(defun frame-of (c x y w h) (area-of c x y w 1) (area-of c x (+ y h -1) w 1) (area-of c x y 1 h) (area-of c (+ x w -1) y 1 h))
(defun disc (c x y r) (loop for j from (- r) to r do (loop for i from (- r) to r do (when (<= (+ (* i i) (* j j)) (* r r)) (dot (+ x i) (+ y j) c)))))
(defun picture-of (x y colors &rest rows)
  "Rows of characters; COLORS says which are drawn and how."
  (loop for row in rows for j from 0 do (loop for ch across row for i from 0 do (let ((c (assoc ch colors))) (when c (dot (+ x i) (+ y j) (cdr c)))))))
(defun cloud (x y) (area-of 0 x (+ y 4) 24 4) (area-of 0 (+ x 4) (+ y 1) 10 4) (area-of 0 (+ x 10) y 8 4))
(defmacro defplace (name colors &rest body)
  `(progn (setq *view* (make-array (* 160 144) :initial-element 1)) ,@body
          (setq *places* (append *places* (list (list* ,name ',colors *view*))))))

(defun window-of (x y w h &optional (glass 0) (bar 3))
  (area-of glass x y w h) (frame-of bar x y w h) (area-of bar (+ x (floor w 2)) y 1 h) (area-of bar x (+ y (floor h 2)) w 1))

(defplace "Fitting room" ("#fff6e8" "#88a8b0" "#d89830" "#302040")
  (area-of 0 64 0 96 144) (area-of 0 0 120 160 24)
  (area-of 2 0 0 2 120) (area-of 2 62 0 2 120) (area-of 2 0 0 64 2) (area-of 3 2 2 1 116) (area-of 3 61 2 1 116)
  (area-of 2 0 118 64 2))

(defplace "Beach" ("#fff8dc" "#78c8e8" "#e8c070" "#205880")
  (disc 0 24 22 10) (cloud 116 12) (cloud 4 48)
  (area-of 3 0 80 48 24) (area-of 3 112 80 48 24)
  (loop for (x y) in '((6 84) (28 88) (14 95) (36 98) (120 86) (140 92) (126 99) (150 84)) do (area-of 0 x y 6 1))
  (area-of 2 0 104 48 16) (area-of 2 112 104 48 16) (area-of 0 0 103 48 1) (area-of 0 112 103 48 1)
  (area-of 2 0 120 160 24) (loop for (x y) in '((10 126) (50 130) (90 124) (130 134) (30 138) (110 140)) do (area-of 0 x y 3 1))
  (area-of 3 140 60 2 50) (loop for j from 0 below 14 for w = (min 18 (+ 4 (* 2 j))) do (loop for i from (- w) below w do (dot (+ 141 i) (+ 48 j) (if (evenp (floor (+ i 20) 6)) 0 2)))))

(defplace "Cafe" ("#fff4dc" "#e0b080" "#98503c" "#302018")
  (area-of 2 0 88 160 32) (area-of 1 48 88 64 32)
  (window-of 6 16 34 44) (area-of 2 7 44 16 15) (area-of 1 25 40 14 19) (area-of 0 10 48 3 4) (area-of 0 17 48 3 4)
  (area-of 3 116 14 40 34) (frame-of 2 116 14 40 34) (loop for y in '(20 27 34 41) for w in '(26 30 22 28) do (area-of 0 (- 136 (floor w 2)) y w 1))
  (area-of 0 4 92 36 4) (area-of 3 20 96 3 20) (area-of 3 14 116 15 3) (area-of 0 10 84 9 8) (area-of 2 26 80 5 12) (disc 0 28 77 4)
  (area-of 3 116 88 44 32) (area-of 0 116 86 44 4) (area-of 2 120 74 14 12) (area-of 0 120 74 14 4) (area-of 0 140 78 12 8) (disc 2 146 75 2)
  (dotimes (j 3) (dotimes (i 20) (area-of (if (evenp (+ i j)) 0 2) (* 8 i) (+ 120 (* 8 j)) 8 8))))

(defplace "Bedroom" ("#fff0f4" "#a898c8" "#e080a8" "#382850")
  (window-of 6 14 34 42 3 0) (disc 0 30 28 5) (disc 3 33 26 4) (dot 14 24 0) (dot 18 44 0) (dot 34 48 0)
  (area-of 2 4 10 38 4) (area-of 2 4 14 4 46) (area-of 2 38 14 4 46)
  (area-of 3 112 70 48 6) (area-of 0 112 76 48 14) (area-of 2 112 90 48 30) (area-of 0 118 78 20 9) (loop for x from 114 below 160 by 12 do (disc 0 x 104 2))
  (area-of 3 8 88 26 32) (area-of 0 10 90 22 12) (area-of 0 10 105 22 12) (area-of 3 19 95 4 2) (area-of 3 19 110 4 2)
  (disc 2 21 78 6) (disc 2 16 72 2) (disc 2 26 72 2) (dot 19 77 3) (dot 23 77 3) (area-of 2 17 84 9 4)
  (frame-of 0 120 20 30 24) (disc 2 135 32 7)
  (area-of 0 0 120 160 24) (loop for y in '(120 128 136) do (area-of 1 0 y 160 1)) (area-of 2 32 126 96 12) (area-of 1 36 128 88 8))

(defplace "Church" ("#fffff0" "#98a0b8" "#c09040" "#282838")
  (loop for x0 in '(8 124) do
    (loop for j below 60 do (let ((w (if (< j 14) (floor (sqrt (- 196 (* (- 14 j) (- 14 j))))) 14))) (loop for i from (- w) below w do (dot (+ x0 14 i) (+ 14 j) (if (or (= (mod i 7) 0) (= (mod j 10) 0)) 3 (if (evenp (+ (floor (+ i 21) 7) (floor j 10))) 0 2)))))))
  (area-of 2 0 84 46 4) (area-of 3 0 88 44 32) (loop for x in '(4 16 28) do (frame-of 2 x 92 9 24))
  (area-of 2 114 84 46 4) (area-of 3 116 88 44 32) (loop for x in '(122 134 146) do (frame-of 2 x 92 9 24))
  (area-of 3 0 120 160 24) (loop for y from 120 below 144 by 2 do (let ((w (+ 34 (floor (- y 120) 2)))) (area-of 2 (- 80 w) y (* 2 w) 2) (area-of 0 (- 82 w) y 2 2) (area-of 0 (+ 80 w) y 2 2))))

(defun letters (x y c word)
  "A sign of letters 3 by 5."
  (loop for ch across word for i from 0
        do (loop for row in (cdr (assoc ch '((#\P "111" "101" "111" "100" "100") (#\E "111" "100" "110" "100" "111") (#\T "111" "010" "010" "010" "010") (#\A "010" "101" "111" "101" "101")
                                            (#\L "100" "100" "100" "100" "111") (#\B "110" "101" "110" "101" "110") (#\K "101" "101" "110" "101" "101") (#\R "110" "101" "110" "101" "101") (#\Y "101" "101" "010" "010" "010"))))
                 for j from 0 do (loop for b across row for k from 0 do (when (char= b #\1) (dot (+ x (* 4 i) k) (+ y j) c))))))
(defun street (&key night snow)
  (let ((glass 0) (wall 2))
    (dolist (x '(0 112)) (area-of wall x 8 46 112) (area-of 3 x 8 46 2)
      (loop for wx in '(6 28) do (window-of (+ x wx) 16 12 20 (if (and night (= wx 28) (= x 0)) 3 glass) 3)))
    (area-of 3 0 48 46 11) (letters 13 51 0 "PETAL") (area-of 3 112 48 46 11) (letters 124 51 0 "BAKERY")
    (dolist (x '(0 112)) (dotimes (i 46) (area-of (if (evenp (floor i 6)) 0 wall) (+ x i) 59 1 (if (< (mod i 6) 1) 5 7)))
      (area-of glass (+ x 4) 72 24 34) (frame-of 3 (+ x 4) 72 24 34) (area-of 3 (+ x 31) 72 12 48) (area-of glass (+ x 33) 76 8 18))
    ;; a dress in one window, bread in the other
    (area-of wall 13 80 6 6) (loop for j below 12 do (area-of wall (- 14 (floor j 2)) (+ 86 j) (+ 4 (* 2 (floor j 2))) 1)) (area-of 3 119 98 18 2) (disc wall 123 95 2) (disc wall 129 95 2) (area-of wall 120 84 16 5) (area-of 3 119 89 18 1)
    (area-of (if snow 0 3) 0 120 160 24) (area-of (if snow 1 wall) 0 120 160 2)
    (unless snow (loop for x from 8 below 160 by 40 do (area-of 0 x 134 20 2)))))

(defplace "Street by day" ("#fffff0" "#90c8f0" "#d87888" "#304060")
  (street) (cloud 60 4) (cloud 88 14))
(defplace "Street, night" ("#f8e898" "#38407a" "#6a5c9c" "#141430")
  (street :night t) (disc 0 98 10 5) (disc 1 101 8 4) (dot 56 6 0) (dot 70 12 0) (dot 84 5 0) (dot 60 20 0) (dot 106 24 0))
(defplace "Street, rain" ("#eef4f4" "#7e96a8" "#587890" "#222c40")
  (street) (loop for (x y w) in '((20 128 24) (100 126 30) (64 138 26) (130 138 20)) do (area-of 2 x y w 2)))
(defplace "Street, snow" ("#ffffff" "#a0bcd8" "#c05870" "#304060")
  (street :snow t) (area-of 0 0 5 47 4) (area-of 0 112 5 47 4) (area-of 0 0 46 47 2) (area-of 0 112 46 47 2) (disc 0 16 112 8) (disc 0 16 100 5) (dot 14 99 3) (dot 18 99 3) (area-of 2 12 104 9 2) (dot 16 109 3) (dot 16 113 3) (area-of 1 0 128 160 1))

;;; ---- tables --------------------------------------------------------------------------------------------------------------------------------

(defconst +scene-tiles+ 144)                    ; the first tile of a place
(defun view-tile (view x y)
  (loop for j below 8 append (let ((low 0) (high 0)) (dotimes (i 8) (let ((v (aref view (+ x i (* 160 (+ y j)))))) (setq low (+ (* 2 low) (logand v 1)) high (+ (* 2 high) (ash v -1))))) (list low high))))
(defparameter *place-tables*                    ; the tiles of each place, and its map
  (loop for (name nil . view) in *places*
        collect (let ((seen nil) (n 0) (map nil))
                  (dotimes (y 18)
                    (dotimes (x 20)
                      (let* ((tile (view-tile view (* 8 x) (* 8 y))) (old (assoc tile seen :test #'equal)))
                        (unless old (setq old (cons tile n)) (push old seen) (incf n))
                        (push (+ (game-constant '+scene-tiles+) (cdr old)) map))))
                  (when (> n 112) (error "~A needs ~D tiles" name n))
                  (list (mapcar #'car (reverse seen)) (nreverse map)))))
(defconst +places+ (length *places*))
(defdata place-art u8 (loop for (tiles) in *place-tables* append (apply #'append tiles)))
(defdata place-art-start u16 (loop with n = 0 for (tiles) in *place-tables* collect n do (incf n (* 16 (length tiles)))))
(defdata place-art-size u16 (loop for (tiles) in *place-tables* collect (* 16 (length tiles))))
(defdata place-map (array u8 +places+ 360) (loop for (nil map) in *place-tables* append map))
(defdata place-colors (array u8 +places+ 8) (loop for (nil colors) in *places* append (apply #'color-bytes colors)))
