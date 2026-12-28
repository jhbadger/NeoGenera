;;;; art.lisp -- the doll and her clothes, drawn by Lisp while the game is built.
;;;;
;;;; She is 64 by 120 pixels, 8 by 15 tiles of the background.  Every cut of clothing is a drawing of that size in which 0 is clear, 1 what is
;;;; beneath (her skin, tights, or the top under a coat), 2 the main colour and 3 the trim.  The game lays the drawings of what she wears over
;;;; each other (see DRESS in engine.lisp).  A tile can only have one palette, that of the uppermost piece in it, so in such a tile
;;;; everything beneath becomes colour 1.  That is why hems, cuffs and waists are at multiples of 8.
;;;;
;;;; What is small (hats, glasses, jewels, bags, locks of hair, her eyes) is made of sprites of 8 by 16, which can be anywhere.
;;;;
;;;; She is symmetrical.  Most of the drawing is done by SPAN, which takes distances from the line down her middle.

(in-package :gb-user)

(defconst +doll-width+ 8) (defconst +doll-height+ 15) (defconst +doll-tiles+ 120)

;;; ---- the pen -------------------------------------------------------------------------------------------------------------------------------

(defparameter *margin* 16)                      ; a drawing for sprites can go beyond her tiles
(defparameter *canvas* nil)                     ; 96 by 152
(defun new-canvas () (make-array (* 96 152) :initial-element 0))
(defun px (x y color)
  (let ((x (+ x *margin*)) (y (+ y *margin*)))
    (when (and (<= 0 x 95) (<= 0 y 151)) (setf (aref *canvas* (+ x (* 96 y))) color))))
(defun at (x y) (aref *canvas* (+ x *margin* (* 96 (+ y *margin*)))))

(defun between (y points n)
  "The Nth number of POINTS, lists that start with a y, at Y, on straight lines between them."
  (let ((before (car points)))
    (dolist (p points (nth n before))
      (when (>= (car p) y)
        (return (if (or (= (car p) y) (eq p before)) (nth n p)
                    (floor (+ (nth n before) (/ (* (- y (car before)) (- (nth n p) (nth n before))) (- (car p) (car before))) 1/2)))))
      (setq before p))))

(defun paint (color x y d) (if (functionp color) (let ((c (funcall color d y x))) (when c (px x y c))) (px x y color)))
(defun half (which color points)
  "Fill, on one side of her or on :BOTH, from the first distance of each of POINTS, (y from to), up to the second.  COLOR can be a function of
the distance, y and x."
  (loop for y from (caar points) to (car (car (last points)))
        do (loop for d from (between y points 1) below (between y points 2)
                 do (unless (eq which :left) (paint color (+ 32 d) y d))
                    (unless (eq which :right) (paint color (- 31 d) y d)))))
(defun span (color &rest points) (half :both color points))
(defun right (color &rest points) (half :right color points))
(defun left (color &rest points) (half :left color points))
(defun box (color x y w h) (dotimes (j h) (dotimes (i w) (px (+ x i) (+ y j) color))))
(defun stamp (x y &rest rows)
  "Pixels as a picture: 1, 2 and 3 are colours, 0 rubs out, anything else is left alone."
  (loop for row in rows for j from 0 do (loop for c across row for i from 0 do (when (digit-char-p c) (px (+ x i) (+ y j) (digit-char-p c))))))
(defun stamps (d y &rest rows)
  "The same on both sides, mirrored, from the distance D outwards."
  (loop for row in rows for j from 0
        do (loop for c across row for i from 0 do (when (digit-char-p c) (px (+ 32 d i) (+ y j) (digit-char-p c)) (px (- 31 d i) (+ y j) (digit-char-p c))))))
(defun edge (from to)
  "Where the drawing has FROM beside something clear, make it TO."
  (let ((found nil))
    (loop for y from -15 below 135 do (loop for x from -15 below 79
      do (when (and (= (at x y) from) (or (= (at (1- x) y) 0) (= (at (1+ x) y) 0) (= (at x (1- y)) 0) (= (at x (1+ y)) 0))) (push (cons x y) found))))
    (dolist (p found) (px (car p) (cdr p) to))))

;; Patterns, for COLOR
(defun every-row (n w) (lambda (d y x) (declare (ignore d x)) (if (< (mod y n) w) 3 2)))
(defun every-column (n w) (lambda (d y x) (declare (ignore y x)) (if (< (mod d n) w) 3 2)))
(defun checks (n) (lambda (d y x) (declare (ignore d)) (if (or (= (mod x n) 0) (= (mod y n) 0)) 3 2)))
(defun dots (n) (lambda (d y x) (declare (ignore d)) (if (and (= (mod y n) 1) (= (mod (+ x (if (evenp (floor y n)) 0 (floor n 2))) n) 1)) 3 2)))
(defun blossoms (d y x) (declare (ignore d)) (let ((a (mod x 8)) (b (mod (+ y (if (< (mod x 16) 8) 0 4)) 8))) (if (or (and (= a 3) (<= 2 b 4)) (and (= b 3) (<= 2 a 4))) 3 2)))

;;; ---- her shape -----------------------------------------------------------------------------------------------------------------------------

(defparameter *torso* '((43 0 5) (44 0 9) (45 0 9) (52 0 9) (56 0 7) (63 0 6) (66 0 7) (72 0 9)))
(defparameter *legs* '((72 0 10) (76 0 10) (78 1 10) (94 2 8) (98 2 8) (103 2 8) (111 3 6)))
(defparameter *feet* '((112 3 6) (115 2 7) (119 2 8)))
(defparameter *arms* '((44 8 11) (46 8 13) (52 11 15) (63 15 19) (64 16 20) (71 16 20) (72 17 20) (75 16 21) (79 17 20)))

(defun part (color shape y0 y1 &key (in 0) (out 0))
  "The part of SHAPE between two rows, wider by OUT and IN."
  (loop for y from y0 to y1
        do (loop for d from (max 0 (- (between y shape 1) in)) below (+ (between y shape 2) out)
                 do (paint color (+ 32 d) y d) (paint color (- 31 d) y d))))
(defun torso (color y0 y1 &optional (out 0)) (part color *torso* y0 y1 :out out))
(defun sleeves (color y0 y1 &optional (out 0)) (part color *arms* y0 y1 :out out))
(defun cuffs (y) (part 3 *arms* (1- y) y))
(defun legs (color y0 y1 &optional (out 0) (in 0)) (part color *legs* y0 y1 :out out :in in))
(defun neck (color &rest points) (apply #'span color points))

;;; ---- the drawings --------------------------------------------------------------------------------------------------------------------------

(defparameter *cloth* nil)                      ; (name . canvas), for the background
(defparameter *sprites* nil)                    ; (name . canvas), for sprites
(defmacro drawing (list name &rest body) `(progn (setq *canvas* (new-canvas)) ,@body (push (cons ',name *canvas*) ,list)))
(defmacro defcloth (name &rest body) "How the cut NAME looks, or one piece that is not like others of its cut." `(drawing *cloth* ,name ,@body))
(defmacro defsprite (name &rest body) `(drawing *sprites* ,name ,@body))
(defun art-of (name list) (cdr (assoc name list :test #'string=)))

;;; Herself, in the palette of her face: 1 skin, 2 lips, 3 the shade of her hair

(defcloth body
  (span 1 '(40 0 3) '(42 0 3) '(43 0 6)) (torso 1 44 72) (sleeves 1 44 79) (legs 1 72 111) (part 1 *feet* 112 119)
  (stamps 18 78 "0" "0"))
;; What she has on when she has nothing on: a white camisole and shorts
(defcloth no-top (torso 2 48 63) (span 0 '(48 0 3) '(49 0 1)) (span 2 '(44 5 7) '(47 5 7)) (torso 3 63 63) (px 31 50 3) (px 32 50 3))
(defcloth no-bottom (torso 2 64 72) (legs 2 72 79) (torso 3 64 64) (legs 3 79 79))

;;; Her head: the palette is that of her hair, 1 skin, 2 hair, 3 the shade in it.  Below row 32 the middle is her face, with 2 her lips

(defun face () (span 1 '(18 0 10) '(31 0 10) '(34 0 9) '(37 0 7) '(39 0 4)))
(defun mouth-shape (kind)
  (ecase kind (smile (span 2 '(36 0 1)) (stamps 0 35 "..2" "22.")) (sad (stamps 0 35 "22." "..2")) (joy (stamps 0 34 "222" "22.") (stamps 0 36 "2"))))
(defun fringe (kind)
  (span 2 '(12 0 3) '(13 0 6) '(15 0 9) '(18 0 11) '(23 0 12))
  (ecase kind
    (even (stamps 0 24 "222222222222" "2.222.222222" "2..2..2..222") (stamps 0 23 "223222322232"))
    (parted (stamps 0 24 "...222222222" "......222222" ".........222") (stamps 0 21 "3" "32" "332") (span 1 '(22 0 1) '(23 0 2)))
    (swept (stamp 20 24 "222222222222222222222222" "22222222222222.....22222" "2222222222..........2222" "222.222..............222")
           (stamp 26 21 "33......." "..333...." "....3333.")))
  (stamps 2 14 "33" "..33" "....3"))
(defun sides (y1 &optional (out 12) (in 9)) (span 2 (list 24 9 12) (list 30 in out) (list y1 (min in 9) out)) (span 3 (list 26 9 10) (list (min y1 34) 9 10)))
(defun shade () (span 3 '(35 9 11) '(37 7 11) '(39 4 11)))        ; hair behind her neck

(defcloth hair-long (face) (fringe 'even) (sides 39 13) (shade) (span 2 '(33 10 13) '(39 10 14)))
(defcloth hair-waves (face) (fringe 'parted) (sides 39 13) (shade) (span 2 '(32 10 13) '(36 10 15) '(39 10 14)) (stamps 11 33 "3" "3" ".3" ".3" "3"))
(defcloth hair-half-up (face) (fringe 'parted) (sides 39 12) (shade) (span 2 '(33 10 12) '(39 10 13)) (span 2 '(8 0 3) '(11 0 5)) (span 3 '(12 0 4)))
(defcloth hair-bob (face) (fringe 'even) (sides 37 14) (shade) (span 2 '(28 10 14) '(36 10 15) '(38 8 14)) (span 3 '(39 5 13)))
(defcloth hair-pixie (face) (fringe 'swept) (sides 29 12) (stamps 9 30 "322" ".22" ".2"))
(defcloth hair-curls (face) (fringe 'even) (sides 39 14) (shade)
  (loop for y in '(16 21 26 31 36) for d in '(9 11 12 12 11) do (span 2 (list y d (+ d 3)) (list (+ y 1) d (+ d 5)) (list (+ y 3) d (+ d 4))) (stamps (+ d 2) (+ y 1) "3" ".3")))
(defcloth hair-ponytail (face) (fringe 'swept) (sides 31 12) (stamps 9 32 "32" ".2"))
(defcloth hair-twin-tails (face) (fringe 'even) (sides 33 12) (stamps 10 34 "2" "2"))
(defcloth hair-braids (face) (fringe 'parted) (sides 37 12) (span 2 '(36 8 11) '(39 7 11)))
(defcloth hair-bun (face) (fringe 'parted) (sides 30 12) (span 2 '(3 0 3) '(5 0 5) '(9 0 5) '(11 0 4)) (stamps 0 11 "3333") (stamps 1 5 "33" "..3"))
(defcloth hair-back                             ; the same from behind, whatever it is
  (span 2 '(12 0 3) '(13 0 6) '(15 0 9) '(18 0 11) '(23 0 12) '(32 0 12) '(37 0 10) '(39 0 6))
  (stamps 0 14 "3" "3" "3" "3" "3") (stamps 5 20 "3" "3" ".3" ".3" ".3" ".3" "..3" "..3" "..3" "..3"))
(defcloth smile (mouth-shape 'smile)) (defcloth sad (mouth-shape 'sad)) (defcloth joy (mouth-shape 'joy))

;;; Tops

(defun shirt (&key (color 2) (hem 63) (sleeve 57) (loose 0))
  (torso color 44 hem loose) (span color '(43 3 6)) (sleeves color 44 sleeve 1))
(defun round-neck (&optional (depth 45)) (span 3 (list 43 3 6) (list (1+ depth) 0 3)) (span 1 (list 43 0 3) (list depth 0 2)))
(defun v-neck (depth) (span 3 (list 43 3 5) (list (+ depth 2) 0 1)) (span 1 (list 43 0 3) (list depth 0 1)))
(defun buttons (from to step) (loop for y from from to to by step do (px 32 y 3)))
(defun collar () (stamps 0 42 "..333" ".3333" "33.33" "3"))

(defcloth tee (shirt :loose 1) (round-neck) (stamp 26 50 "333.33.333.." "3...3.3.3..3" "33..33..3.33" "3...3.3.333."))
(defcloth plaintee (shirt) (round-neck) (cuffs 57))
(defcloth t-tee-bunny (shirt) (round-neck) (cuffs 57) (stamp 28 48 ".3...3." ".3...3." ".33.33." "3333333" "3.333.3" "3333333" ".33333."))
(defcloth t-tee-berry (shirt) (round-neck) (cuffs 57) (stamp 28 49 ".1.1.1." "3333333" "3313133" ".33333." ".31333." "..333.." "...3..."))
(defcloth t-tee-cat (shirt) (round-neck) (cuffs 57) (stamp 33 48 "3...3" "33333" "3.3.3" "33333"))
(defcloth t-tee-sakura (shirt :hem 61) (round-neck) (sleeves #'blossoms 44 57 1) (stamp 29 52 ".3.3." "33333" ".333." ".3.3."))
(defcloth croptee (shirt :hem 57) (round-neck) (torso 0 56 57) (stamp 28 48 ".33.33." "3333333" "3333333" ".33333." "..333.." "...3..."))
(defcloth stripe (shirt :color (every-row 4 2) :sleeve 71) (round-neck))
(defcloth blouse (shirt :sleeve 54) (sleeves 2 45 53 4) (sleeves 3 54 55 1) (collar) (buttons 48 62 3) (stamps 9 47 "3" "3" "3"))
(defcloth silk (shirt :sleeve 71) (v-neck 47) (cuffs 71) (stamps 2 50 "3" "3" ".3" ".3") (stamps 6 54 "3" "3" "3") (buttons 51 62 4))
(defcloth tank (torso 2 47 63) (span 2 '(43 4 7) '(47 3 8)) (span 1 '(43 0 4) '(47 0 2)) (stamps 4 43 "3" "3" "3" "3") (torso 3 62 63) (stamps 7 50 "3" "3" "3" "3" "3" "3"))
(defcloth croptank (torso 2 47 55) (span 2 '(43 4 6) '(47 3 8)) (span 1 '(43 0 4) '(47 0 2)) (torso 3 55 55) (stamps 0 48 "33"))
(defcloth t-hitomi (torso 2 45 55) (span 2 '(43 3 6)) (span 1 '(43 0 3) '(45 0 2)) (span 3 '(46 0 2)) (torso 3 54 55) (stamps 5 45 "3" "3" ".3" ".3" ".3" ".3" ".3" ".3" ".3"))
(defcloth camitop (torso 2 49 63) (span 3 '(43 5 6) '(48 5 6)) (stamps 0 48 "2...2222" "33.33333") (buttons 52 62 4))
(defcloth crophoodie (shirt :hem 55 :sleeve 71 :loose 1) (span 2 '(41 4 8) '(45 2 7)) (round-neck 44) (torso 3 55 55 1) (cuffs 71) (stamps 1 46 "3" "3" "3" "3" "3"))
(defcloth hoodie (shirt :sleeve 71 :loose 2) (span 2 '(41 4 8) '(45 2 7)) (round-neck 44) (torso 3 63 63 2) (cuffs 71) (stamps 1 46 "3" "3" "3" "3")
  (stamp 26 52 "33.33.3.33.." "3.3333.3.3.." "33.3.3.3.3.." "3.33.3.33..."))
(defcloth offshoulder (torso 2 48 63) (sleeves 2 48 71 1) (span 3 '(48 0 9)) (stamps 2 54 "3" ".3" "..3"))
(defcloth turtleneck (shirt :sleeve 63) (span 2 '(40 0 4) '(43 0 5)) (span 3 '(43 0 4)) (cuffs 63) (loop for d in '(2 5) do (span 3 (list 48 d (1+ d)) (list 62 d (1+ d)))))
(defcloth scoopknit (shirt :sleeve 71) (round-neck 48) (cuffs 71) (torso 3 63 63))
(defcloth uglysweater (shirt :sleeve 71 :loose 1) (round-neck) (torso 3 62 63 1) (cuffs 71) (stamp 27 49 "3...3....3" "33.33.3.33" ".333...3.." ".333333333" "..33333333" "..3.3..3.3") (torso (lambda (d y x) (declare (ignore d y)) (if (evenp x) 3 2)) 58 58 1))
(defcloth santatop (torso 2 48 63) (torso 3 46 48) (span 3 '(47 8 11) '(49 8 11)) (torso 3 62 63) (px 31 52 3) (px 32 52 3) (px 31 56 3) (px 32 56 3))

;;; Dresses: a bodice, and a skirt from the waist

(defun skirt (color hem &optional (flare 16) (waist 7) (y0 64)) (span color (list y0 0 waist) (list (min hem (+ y0 8)) 0 (min flare (+ waist 5))) (list hem 0 flare)))
(defun hem (y flare &optional (rows 1)) (span 3 (list (- y rows -1) 0 flare) (list y 0 flare)))
(defun folds (y0 y1 &rest distances) (dolist (d distances) (span 3 (list y0 (floor d 2) (+ 1 (floor d 2))) (list y1 d (1+ d)))))

(defcloth sundress (torso 2 49 63) (span 2 '(44 5 7) '(48 4 8)) (skirt 2 95 16) (torso 3 63 63) (hem 95 16) (stamps 0 49 "3.3.3.3.") (folds 70 92 5 11))
(defcloth shirtdress (shirt :sleeve 63) (collar) (cuffs 63) (skirt 2 95 14) (torso 3 63 64) (buttons 48 92 4) (folds 72 94 9))
(defcloth floral (shirt :color #'blossoms :sleeve 57) (v-neck 48) (skirt #'blossoms 95 15) (torso 3 63 63) (hem 95 15))
(defcloth d-runway (shirt :color #'blossoms :sleeve 53) (sleeves 2 45 53 3) (v-neck 46) (skirt #'blossoms 103 19) (torso 3 62 64) (hem 103 19 2) (folds 72 101 7 13) (stamp 27 60 "33...33" "333.333" "33.3.33" "..3.3.." ".3...3."))
(defcloth lbd (torso 2 49 63) (span 2 '(44 5 6) '(48 4 8)) (span 3 '(44 6 7) '(48 8 9)) (skirt 2 87 11 7) (hem 87 11) (stamps 3 60 "3" ".3" "..3" "...3" "...3"))
(defcloth frilly (shirt :sleeve 54) (sleeves 2 45 53 4) (sleeves 3 54 55 2) (collar) (skirt 2 95 18 8) (torso 3 63 63) (stamps 0 48 "33" "3.3" "33" "3.3" "33" "3.3")
  (span (lambda (d y x) (declare (ignore d)) (if (or (= y 80) (= y 94) (= (mod (+ x y) 3) 0)) 3 2)) '(79 0 13) '(81 0 13)) (span (lambda (d y x) (declare (ignore d)) (if (or (= y 93) (= (mod x 3) 0)) 3 2)) '(92 0 18) '(95 0 18)))
(defcloth maid (shirt :sleeve 54) (sleeves 2 45 53 4) (sleeves 3 54 55 1) (collar) (skirt 2 95 17 8) (span 3 '(49 3 6) '(60 2 5)) (span 3 '(56 0 4) '(63 0 6)) (span 3 '(64 0 7) '(72 0 9) '(84 0 10) '(88 0 6)) (stamps 0 66 "2" "2") (span (lambda (d y x) (declare (ignore d y)) (if (evenp x) 3 2)) '(94 0 17) '(95 0 17)) (px 31 46 2) (px 32 46 2))
(defcloth alice (shirt :sleeve 54) (sleeves 2 45 53 4) (sleeves 3 54 55 1) (collar) (skirt 2 95 17 8) (torso 3 60 63) (span 3 '(66 0 7) '(86 0 11)) (span 2 '(68 0 6) '(84 0 9)) (stamp 28 74 "3.....3" "3333333" "3.....3") (hem 95 17))
(defcloth gown (torso 2 48 63) (span 2 '(46 0 9)) (span 3 '(46 0 9)) (sleeves 2 47 53 2) (sleeves 3 53 53 2) (skirt 2 118 20 7) (torso 3 62 64) (span 3 '(66 0 1) '(118 7 8)) (hem 118 20 2) (stamps 0 49 ".3" "333" ".3") (stamps 13 100 ".3" "333" ".3") (stamps 8 86 ".3" "333" ".3"))
(defcloth magical (torso 2 47 63) (span 2 '(44 4 7)) (sleeves 3 45 50 3) (skirt 2 87 18 8) (torso 3 63 63) (hem 87 18 3) (stamp 26 46 "33......33" "3333..3333" "3333333333" "333.33.333" "33.3..3.33" "..3....3..") (folds 66 86 6 12))
(defcloth yukata (shirt :color #'blossoms :sleeve 57) (span #'blossoms '(46 8 14) '(58 11 20) '(71 13 21)) (torso 3 56 65 1) (span #'blossoms '(66 0 8) '(76 0 10) '(111 0 9)) (span 3 '(43 3 4) '(50 0 1)) (span 1 '(43 0 3) '(48 0 1)) (right 3 '(66 1 2) '(111 4 5)) (stamps 0 60 "222222222"))
(defcloth reindeer (shirt :sleeve 63) (sleeves 3 60 63 2) (span 3 '(42 2 7) '(45 0 5)) (skirt 2 87 14) (hem 87 14 4) (span 3 '(50 0 3) '(62 0 4)) (stamps 0 47 "22" "22"))
(defcloth treedress (torso 2 48 63) (span 2 '(44 5 6) '(48 4 9)) (span 2 '(56 0 6) '(66 0 12)) (span 3 '(66 0 12)) (span 2 '(67 0 8) '(77 0 15)) (span 3 '(77 0 15)) (span 2 '(78 0 11) '(87 0 18)) (span 3 '(87 0 18))
  (loop for (d y) in '((2 53) (6 61) (1 71) (8 73) (4 82) (12 83)) do (stamps d y "33" "33")))
(defcloth wedding (shirt :sleeve 71) (sleeves (lambda (d y x) (declare (ignore d)) (if (evenp (+ x y)) 3 2)) 46 71) (span 3 '(44 3 9) '(47 0 8)) (span 1 '(43 0 3) '(45 0 2)) (skirt 2 119 27 7) (torso 3 63 64) (folds 70 118 6 13 20) (hem 119 27 1))

;;; Skirts and trousers

(defun waistband () (span 3 '(64 0 7) '(65 0 7)))
(defcloth pleated (skirt (checks 6) 87 14) (waistband) (folds 68 86 5 10))
(defcloth s-micro-pleat (skirt 2 87 14) (waistband) (folds 67 87 3 6 9 12))
(defcloth mini (skirt 2 87 11) (waistband) (hem 87 11))
(defcloth s-leather (skirt 2 87 11) (waistband) (stamps 5 68 "3" "3" ".3" ".3" ".3" ".3") (px 31 66 3))
(defcloth pencil (span 2 '(64 0 7) '(72 0 10) '(95 0 9)) (waistband) (span 3 '(88 0 1) '(95 0 1)))
(defcloth long (skirt 2 111 17) (waistband) (folds 68 111 3 8 13))
(defcloth skater (skirt 2 87 16) (waistband) (hem 87 16) (stamp 36 76 ".33.33." "3333333" "3333333" ".33333." "..333.." "...3..."))
(defcloth s-grid (skirt (checks 4) 87 16) (waistband))
(defcloth bowskirt (skirt 2 87 17) (waistband) (hem 87 17) (folds 72 86 6 12) (stamp 26 64 "333..33..333" "333333333333" "333..33..333" ".....33....." "....3..3...." "...3....3..."))
(defcloth ruffleskirt (skirt 2 87 15) (waistband) (span (lambda (d y x) (declare (ignore d y)) (if (= (mod x 3) 0) 2 3)) '(75 0 12) '(76 0 12)) (span (lambda (d y x) (declare (ignore d y)) (if (= (mod x 3) 0) 2 3)) '(86 0 15) '(87 0 15)))
(defcloth santaskirt (skirt 2 87 15) (hem 87 15 4) (span 3 '(64 0 7) '(64 0 7)) (stamp 28 66 "33333333" "3......3" "3.3333.3" "3......3" "33333333"))

(defun trousers (color y1 &optional (out 0)) (torso color 64 72 (min out 1)) (legs color 72 y1 out (if (> out 1) 1 0)) (stamps 0 72 "3" "3" "3"))
(defcloth jeans (trousers 2 111 1) (waistband) (px 31 65 2) (px 32 65 2) (stamps 4 68 "3333" "3" "3") (legs 3 111 111 1))
(defcloth s-skinny (trousers 2 111) (waistband) (stamps 8 72 "3" "3" "3"))
(defcloth s-hitomi (trousers 2 111 1) (span (lambda (d y x) (declare (ignore y x)) (if (evenp d) 3 2)) '(64 0 7) '(65 0 7)) (stamps 3 82 "3333" "1111" "3333") (stamps 4 97 "333" "111" "33") (legs 3 111 111 1))
(defcloth slacks (trousers 2 111 1) (span 3 '(64 0 7)) (loop for d in '(5) do (span 3 '(76 5 6) '(110 5 6))))
(defcloth track (trousers 2 111 1) (span 3 '(64 0 7)) (part (lambda (d y x) (declare (ignore x)) (if (>= d (- (between y *legs* 2) 1)) 3 2)) *legs* 72 111 :out 1))
(defcloth shorts (torso 2 64 72 1) (legs 2 72 87 1) (waistband) (px 31 65 2) (px 32 65 2) (stamps 0 72 "3" "3" "3") (legs 3 87 87 1))
(defcloth s-ripped-shorts (torso 2 64 72 1) (legs 2 72 84 1) (waistband) (stamps 0 72 "3" "3" "3") (legs (lambda (d y x) (declare (ignore d y)) (if (evenp x) 3 nil)) 85 86 1) (stamps 4 77 "333" "1.1"))
(defcloth cargo (trousers 2 109 2) (waistband) (stamps 7 84 "33333" "3...." "3...." "3...." "33333") (legs 3 110 111 1))

;;; Coats and jackets.  The open ones show what is under them in the middle; colour 1 there is that of the top

(defun open-front (hem &key (sleeve 71) (wide 1) (gap 3))
  (torso 2 44 hem wide) (span 2 '(43 4 7)) (sleeves 2 44 sleeve 2) (span 0 (list 43 0 4) (list 50 0 gap) (list hem 0 gap)) (span 3 (list 43 4 5) (list 50 gap (1+ gap)) (list hem gap (1+ gap))))
(defcloth jacket (open-front 63) (cuffs 71) (torso 3 62 63 1) (span 0 '(44 0 2) '(63 0 3)) (stamps 5 53 "333"))
(defcloth o-varsity (open-front 63) (sleeves 3 47 71 2) (sleeves 2 70 71 2) (torso 3 63 63 1) (span 0 '(44 0 2) '(63 0 3)) (stamps 5 50 ".3" "333" ".3"))
(defcloth o-beach (open-front 71 :wide 2) (torso (every-column 4 2) 47 71 2) (sleeves (every-row 4 2) 46 71 2) (span 0 '(43 0 4) '(71 0 3)))
(defcloth o-leather (open-front 63) (stamps 3 45 "333" "3333" ".333" "..33" "..3") (cuffs 71) (torso 3 63 63 1) (span 0 '(44 0 2) '(63 0 3)) (stamps 6 56 "33"))
(defcloth blazer (open-front 71) (torso (checks 6) 47 71 1) (sleeves (checks 6) 46 71 2) (span 0 '(43 0 4) '(52 0 2) '(71 0 3)) (span 2 '(43 4 6) '(53 2 4)) (span 3 '(43 6 7) '(53 4 5)))
(defcloth airjacket (torso 2 44 71 1) (span 2 '(43 0 6)) (sleeves 2 44 71 1) (cuffs 71) (buttons 48 70 5) (span 3 '(43 0 5)) (torso 3 71 71 1) (stamp 35 50 "3.3.3" ".333."))
(defcloth trench (torso 2 44 64 2) (span 2 '(43 0 6)) (sleeves 2 44 71 2) (skirt 2 103 14 9) (span 3 '(64 0 9) '(66 0 9)) (cuffs 70) (stamps 2 43 "3333" "3.33" ".3.3" "..3") (stamps 3 50 "3") (stamps 3 56 "3") (stamps 3 72 "3") (stamps 3 80 "3") (span 3 '(67 0 1) '(103 0 1)) (stamp 30 63 "3333" "3223" "3223" "3223" "3333"))
(defcloth woolcoat (torso 2 44 64 2) (sleeves 2 44 71 2) (sleeves 3 68 71 2) (skirt 2 103 18 9) (hem 103 18 4) (span 3 '(40 3 7) '(43 0 10) '(46 0 9)) (stamps 2 52 "33" "33") (stamps 2 60 "33" "33") (stamps 2 72 "33" "33") (stamps 2 84 "33" "33"))
(defcloth bathrobe (torso 2 44 66 3) (sleeves 2 44 71 3) (sleeves 3 69 71 3) (span 2 '(64 0 12) '(103 0 14)) (span 3 '(41 3 7) '(62 0 4)) (span 1 '(43 0 3) '(52 0 1)) (span 3 '(62 0 9) '(65 0 9)) (stamps 1 66 "3" "3" ".3" ".3" ".3" ".3" ".3" ".3") (hem 103 14 3))

;;; Night things

(defcloth nightgown (shirt :sleeve 71) (sleeves 2 44 71 2) (span 3 '(40 0 4) '(42 0 5)) (skirt 2 111 15 9 60) (span 3 '(56 0 8)) (cuffs 71) (hem 111 15 3) (hem 100 14) (buttons 45 54 3) (folds 66 98 5 10))
(defun moon (x y) (stamp x y "..333." ".33..." "33...." "33...." "33...3" ".3333."))
(defcloth pjtee (shirt :sleeve 63 :loose 1) (round-neck) (cuffs 63) (moon 29 49))
(defcloth z-shirt (shirt :sleeve 63 :loose 2) (span 2 '(60 0 9) '(87 0 12)) (round-neck) (moon 29 50) (cuffs 63) (hem 87 12))
(defcloth onesie (shirt :sleeve 71 :loose 1) (sleeves 2 44 71 2) (torso 2 64 72 2) (legs 2 72 111 2 1) (span 3 '(48 0 4) '(56 0 6) '(70 0 6) '(76 0 3)) (span 2 '(41 4 9) '(45 0 8)) (sleeves 3 69 71 2) (legs 3 108 111 1) (buttons 46 47 1))
(defcloth pjshirt (shirt :color (every-column 4 1) :sleeve 71 :loose 1) (span 2 '(43 3 7) '(49 0 4)) (v-neck 46) (cuffs 71) (torso 3 71 71 0) (span 0 '(64 0 12) '(72 0 12)))
(defcloth z-tartan (shirt :color (checks 6) :sleeve 71 :loose 1) (v-neck 46) (cuffs 71))
(defcloth z-shortie (shirt :sleeve 57 :loose 1) (v-neck 47) (cuffs 57) (span 3 '(47 0 1) '(63 0 1)) (stamps 4 54 "333"))
(defcloth pjlegs (trousers (every-column 4 1) 111 2) (span 3 '(64 0 7)))
(defcloth z-tartan-legs (trousers (checks 6) 111 2) (span 3 '(64 0 7)))
(defcloth z-moon-legs (trousers (dots 8) 111 2) (span 3 '(64 0 7)))
(defcloth pjshorts (torso 2 64 72 1) (legs 2 72 87 2) (span 3 '(64 0 7)) (stamps 0 72 "3" "3" "3") (legs 3 87 87 2))

;;; Swimsuits

(defcloth onepiece (torso 2 47 72) (span 2 '(43 4 6) '(47 3 7)) (span 1 '(43 0 4) '(48 0 2)) (stamps 7 47 "3" "3" "3" "3") (span 3 '(49 0 2)) (span 2 '(72 0 9) '(75 0 5) '(77 0 2)) (stamps 5 74 "333"))
(defcloth haltersuit (torso 2 48 72) (span 2 '(42 2 4) '(48 1 8)) (loop for y from 54 to 70 by 4 do (torso 3 y y -2)) (span 2 '(72 0 10) '(77 0 9)) (span 3 '(77 0 9)))
(defcloth bikini (torso (dots 4) 47 55) (span 2 '(43 5 6) '(47 4 6)) (span 0 '(44 0 3) '(48 0 1)) (torso 3 55 55) (torso (dots 4) 67 72) (legs (dots 4) 72 75) (span 2 '(75 0 4) '(77 0 2)) (torso 3 67 67))
(defcloth frillbikini (torso (every-row 4 1) 47 55) (span 2 '(43 3 4) '(47 2 5)) (span (lambda (d y x) (declare (ignore d)) (if (evenp (+ x y)) 3 2)) '(54 0 9) '(57 0 9)) (torso 2 67 72) (legs 2 72 77) (span (lambda (d y x) (declare (ignore d)) (if (evenp (+ x y)) 3 2)) '(66 0 8) '(70 0 11)) (stamp 29 49 "33.33" ".333." "33.33"))
(defcloth ringbikini (torso (every-row 3 1) 47 55) (span 2 '(43 4 5) '(47 3 6)) (torso (every-row 3 1) 67 72) (legs (every-row 3 1) 72 75) (span 2 '(75 0 4) '(77 0 2)) (stamps 0 50 "0" "0"))

;;; Tights and socks

(defun stockings (color y0) (legs color y0 111) (part color *feet* 112 119))
(defcloth tights (torso 2 66 72) (stockings 2 72))
(defcloth l-striped (torso (every-row 8 4) 66 72) (stockings (every-row 8 4) 72))
(defcloth l-candy (torso (every-row 6 3) 66 72) (stockings (every-row 6 3) 72))
(defcloth overknee (stockings 2 88) (legs 3 88 89))
(defcloth warmers (legs (lambda (d y x) (declare (ignore d x)) (if (= (mod y 4) 0) nil 1)) 97 111 1 1))

;;; Shoes.  Row 112 is the top of her foot

(defun shoe (color y0) (part color '((111 3 6) (112 2 7) (115 1 8) (119 1 9)) y0 119))
(defcloth sneakers (shoe 2 113) (stamps 1 119 "33333333") (stamps 3 114 "33" ".." "333") (stamps 6 116 "3" "3"))
(defcloth hightops (shoe 2 112) (legs 2 105 111 1) (stamps 1 118 "3333333" "33333333") (stamps 3 106 "33" ".." "33" ".." "33" ".." "33" ".." "333"))
(defcloth maryjane (legs 3 104 111) (part 3 *feet* 112 115) (shoe 2 116) (part 2 *feet* 114 114))
(defcloth pumps (stamps 2 114 "2...2" "2...22" "22..22" "222222" ".22222" "..3.22"))
(defcloth stiletto (stamps 2 113 "2...2" "2...2" "22..22" "22..22" "222222" ".2222" "..22.3"))
(defcloth strappy (part 2 *feet* 112 112) (stamps 2 115 "2.2.2" ".2.2.2" "2.2.22" ".22222" "..2..3") (legs 2 109 109))
(defcloth platform (shoe 2 113) (stamps 3 112 "1..1" "1..1" "1111") (stamps 1 116 ".222222" "33333333" "33333333" "33333333"))
(defcloth wedge (legs (lambda (d y x) (declare (ignore y)) (if (evenp (+ d x)) 2 nil)) 104 104) (legs 2 105 105) (legs 2 109 109) (stamps 2 113 "2..2" "2222" "22222" "222222" "333333" "3333333" "3333333"))
(defcloth ankleboot (shoe 2 112) (legs 2 104 111 1) (legs 3 104 105 1) (stamps 3 108 "3.3" ".3" "3.3") (stamps 1 119 "33333333"))
(defcloth kneeboot (shoe 2 112) (legs 2 96 111 1) (legs 3 96 97 1) (stamps 1 119 "33333333") (stamps 3 108 "333"))
(defcloth fluffy (shoe 2 112) (legs 2 100 111 2 1) (legs 3 100 103 2 1) (stamps 1 119 "33333333") (stamps 4 106 "3" ".." ".3" ".." "3"))
(defcloth rainboot (shoe 2 112) (legs 2 98 111 1) (legs 3 98 99 1) (stamps 1 118 "33333333" "33333333") (stamps 5 104 "3" "3" "3" "3"))
(defcloth sandal (stamps 2 113 "2..2" ".22" ".22.2" "222222" "......" "3333333") (stamps 1 118 "22222222"))
(defcloth flipflop (stamps 2 114 "..2" ".2.2" "2...2") (stamps 1 118 "22222222" "33333333"))
(defcloth bunnyslipper (shoe 2 113) (stamps 3 108 "2.2" "2.2" "3.3" "222" "222") (stamps 3 115 "3..3" "" ".33"))
(defcloth mule (stamps 2 113 "33333" "333333" "2333322" "222222" ".22222" "..2.22"))

;;; Sprites -------------------------------------------------------------------------------------------------------------------------------------
;;; Eyes: 1 white, 2 the colour of her eyes, 3 dark

(defsprite eyes (stamps 3 25 ".3333." "333333" "3222.3" ".21221" ".22221" ".2331." "..22..") (stamps 3 22 "..333"))
(defsprite eyes-shut (stamps 3 27 "......" "3....3" ".3333.") (stamps 3 22 "..333"))
(defsprite eyes-joy (stamps 3 26 ".3333." "3....3" "3....3") (stamps 3 21 "..333"))
(defsprite eyes-sad (stamps 3 26 ".3333." "322223" ".21221" ".2331." "..22..") (stamps 3 22 ".33" "...33"))

;;; Locks of hair, before her shoulders and from behind: 1 the light on it, 2 hair, 3 shade

(defsprite long (span 2 '(38 9 14) '(56 8 13) '(62 9 12)) (span 1 '(42 11 12) '(52 10 11)) (span 3 '(44 9 10) '(60 9 10)))
(defsprite waves (span 2 '(38 10 14) '(43 9 15) '(48 9 13) '(54 8 14) '(60 9 13) '(62 10 12)) (span 1 '(42 12 13) '(46 13 14)) (span 3 '(48 10 11) '(58 11 12)))
(defsprite half-up (span 2 '(38 10 13) '(56 9 13) '(60 10 12)) (span 3 '(44 10 11) '(56 10 11)))
(defsprite curls (loop for (y d) in '((38 10) (43 9) (48 10)) do (span 2 (list y d (+ d 4)) (list (+ y 2) (- d 1) (+ d 5)) (list (+ y 4) d (+ d 4))) (stamps (+ d 1) (+ y 1) "3" ".3" "..1")))
(defsprite ponytail (right 2 '(14 9 13) '(18 11 18) '(30 14 20) '(42 14 19) '(50 13 16)) (right 1 '(20 15 16) '(34 17 18)) (right 3 '(24 13 14) '(46 14 15)) (stamp 42 14 "33" "33" "33"))
(defsprite twin-tails (span 2 '(17 11 14) '(22 12 19) '(38 14 21) '(50 14 19) '(56 14 16)) (span 1 '(24 16 17) '(36 18 19)) (span 3 '(26 13 14) '(50 15 16)) (stamps 11 17 "33" "33" "33"))
(defsprite braids (loop for y from 38 to 60 by 5 do (span 2 (list y 9 11) (list (+ y 2) 8 13) (list (+ y 4) 9 12)) (stamps 9 (+ y 1) "3" ".3" "..3")) (stamps 9 62 "33" "22" "2"))
(defsprite back-long (span 2 '(36 0 11) '(60 0 12) '(70 0 9)) (span 3 '(38 3 4) '(68 4 5)) (span 3 '(40 8 9) '(66 8 9)) (span 1 '(44 6 7) '(52 6 7)))
(defsprite back-curls (span 2 '(36 0 13) '(50 0 13) '(54 0 9)) (stamps 1 40 "3...3...3" ".3...3...3" "" "" "..3...3" "...3...3" "" "" "3...3...3" ".3...3..."))
(defsprite back-ponytail (span 2 '(20 0 3) '(26 0 5) '(46 0 5) '(56 0 2)) (stamps 0 18 "333" "333") (span 1 '(28 2 3) '(40 2 3)) (span 3 '(30 0 1) '(50 0 1)))

;;; Hats and bows: 1 main, 2 trim, 3 dark

(defsprite ribbon (stamp 33 7 "3333.....3333" "31113...31113" "311113.311113" "3111122211113" "3111122211113" "311113231113." ".31133.3113.." "..33....33..."))
(defsprite headband (span 1 '(13 0 7) '(15 0 10) '(18 0 12) '(20 0 12)) (span 0 '(16 0 8) '(20 0 11)) (span 2 '(13 0 4)))
(defsprite hairband (span 1 '(15 0 10) '(18 0 12)) (span 2 '(15 0 10)))
(defsprite sweatband (span 1 '(18 0 12) '(22 0 13)) (span 2 '(20 0 13)))
(defsprite flower (stamp 40 15 "..11.11.." ".1111111." ".1112111." "..12221.." ".1112111." ".1111111." "..11.11.."))
(defsprite strawhat (span 1 '(5 0 6) '(8 0 9) '(16 0 10)) (span 2 '(13 0 10) '(16 0 10)) (span 1 '(17 0 16) '(19 0 21) '(20 0 20)) (span 3 '(21 0 19)) (span 3 '(5 0 6)))
(defsprite floppyhat (span 1 '(5 0 6) '(8 0 9) '(15 0 10)) (span 2 '(13 0 10) '(15 0 10)) (span 1 '(16 0 16) '(18 0 21) '(20 11 23) '(22 16 22)) (span 1 '(19 0 14)) (span 2 '(20 0 13)))
(defsprite buckethat (span (lambda (d y x) (declare (ignore d)) (if (evenp (+ (floor x 2) (floor y 2))) 1 2)) '(7 0 8) '(9 0 10) '(16 0 11) '(20 0 15)) (span 3 '(21 0 15)))
(defsprite cap (span 1 '(8 0 7) '(11 0 10) '(17 0 12)) (span 2 '(18 0 12) '(19 0 12)) (stamps 0 15 "22222" "111122" "11112") (stamps 0 7 "33"))
(defsprite toque (span 1 '(6 0 7) '(9 0 10) '(16 0 12)) (span 2 '(9 0 10) '(11 0 11)) (span 1 '(16 0 13) '(20 0 13)) (span 2 '(-1 0 3) '(1 0 4) '(4 0 4) '(5 0 2)) (span 3 '(15 0 12)))
(defsprite pillbox (span 1 '(8 0 8) '(15 0 9)) (span 3 '(15 0 9)) (stamps 0 11 "2222" "22"))
(defsprite tiara (stamps 0 9 "1" "11" "21...1" "211..1" "1111.11" "11111111" "..1111111"))
(defsprite catears (stamps 4 5 "...3" "..313" "..3123" ".31223" ".312213" "3122213" "3111113"))
(defsprite bunnyears (stamps 3 -4 "..33" ".3113" ".3123" "31223" "31223" "31223" "31223" "31223" "31213" "31213" ".3113" ".3113" ".3113" "..113" "..113"))
(defsprite antlers (stamps 4 0 "..1...1" "..1..11" "..11.1." "1..111." "11..1.." ".1111.." "..11..." "..1...." ".11...." ".11....") (stamps 8 12 ".222" "21122" ".222"))
(defsprite santahat (span 1 '(4 0 4) '(8 0 8) '(14 0 11)) (right 1 '(3 0 6) '(6 4 12) '(12 8 15)) (span 2 '(15 0 13) '(19 0 13)) (stamp 45 12 ".222" "22222" "22222" "22222" ".222") (span 3 '(14 0 11)))
(defsprite startopper (stamps 0 2 "1" "1" "11" "11" "1111111" "21111" "2111" "2211" "1111" "11.11" "1...1") (span 3 '(14 0 5)))
(defsprite veil (span 1 '(13 0 8) '(15 0 11) '(20 0 14)) (span 0 '(16 0 9) '(20 0 12)) (span (lambda (d y x) (declare (ignore d)) (if (evenp (+ x y)) 1 nil)) '(20 12 16) '(40 13 20) '(62 14 23)) (span 1 '(20 15 16) '(40 19 20) '(62 22 23)) (stamps 0 13 "2.2.2.2"))
(defsprite sleepmask (span 1 '(24 0 12) '(32 0 12)) (span 1 '(26 0 13) '(30 0 13)) (stamps 4 27 "2...2" ".222." "2.2.2"))

;;; Glasses: 1 main, 2 trim, 3 dark

(defsprite round (stamps 2 24 "..1111." ".1....1" "1.....1" "1.....1" "1.....1" "1.....1" ".1....1" "..1111."))
(defsprite square (stamps 1 25 "111111111" "111....11" ".11....11" ".11....11" ".11....11" ".11111111"))
(defsprite cateye (stamps 1 24 "......111" "111111111" ".12...111" ".1.....1." ".1....11." "..11111.."))
(defsprite shades (stamps 1 24 ".1111111." "111111111" "112111111" "112111111" ".12111111" ".11111111" "..111111."))
(defsprite heartshades (stamps 1 25 "111.111.1" ".1121111." ".1211111." ".1111111." "..11111.." "...111..." "....1...."))
(defsprite rednose (stamps 0 30 "11" "11" "11" "1") (px 31 31 2))

;;; Scarves: 1 main, 2 trim, 3 dark

(defun striped (n) (lambda (d y x) (declare (ignore d x)) (if (< (mod y (* 2 n)) n) 1 2)))
(defsprite knitscarf (span (striped 3) '(39 0 7) '(42 0 9) '(46 0 7)) (box 1 34 46 6 20) (loop for y from 46 below 66 do (loop for x from 34 below 40 do (when (< (mod y 6) 3) (px x y 2)))) (stamp 34 66 "1.1.1."))
(defsprite plaidscarf (span (lambda (d y x) (declare (ignore d)) (if (or (= (mod x 5) 0) (= (mod y 5) 0)) 2 1)) '(39 0 9) '(43 0 13) '(50 0 14) '(56 0 8) '(60 0 3)))
(defsprite neckerchief (span 1 '(42 0 5) '(44 0 5) '(46 0 1)) (stamp 27 46 "11.1111." "111..121" "1.....11") (px 30 43 2) (px 34 44 2))

;;; Bags: 1 main, 2 trim, 3 dark.  Her hand is at 48 to 52, 72 to 79

(defsprite tote (box 2 47 74 1 8) (box 2 53 74 1 8) (box 1 44 80 13 14) (stamp 47 83 "33.2.2." ".3.222." ".3..2.." "" "3..3.3." "33.3.3." "3.33.3."))
(defsprite cross (loop for i from 0 to 24 do (px (- 41 i) (+ 46 i) 2)) (box 1 12 70 12 9) (box 3 12 79 12 1) (stamp 12 70 "111111111111" "1.1.1221.1.1") (box 2 17 73 2 2))
(defsprite backpack (span 2 '(44 6 7) '(60 7 8)) (span 1 '(48 14 17) '(62 15 18)))
(defsprite clutch (box 1 44 77 14 9) (box 3 44 86 14 1) (stamp 49 76 ".22." "2222"))
(defsprite flightbag (box 2 48 74 1 6) (box 2 55 74 1 6) (box 1 44 80 16 11) (box 2 44 80 16 1) (stamp 47 84 "2..22..2" "22222222" "..2222"))
(defsprite umbrella (box 2 54 20 2 60) (loop for y from 8 for w in '(3 6 8 10 11 12 13 13 14 14 14 14) do (box 1 (- 55 w) y (* 2 w) 1)) (loop for x from 42 below 70 by 7 do (box 0 x 19 3 1)) (box 3 55 5 1 3) (box 3 51 80 4 1))
(defsprite bubble (box 2 54 9 1 70) (loop for y from 8 for w in '(3 6 8 9 10 11 12 12 13 13 13 13 13 13) do (px (- 55 w) y 1) (px (+ 54 w) y 1) (px (- 55 (floor w 2)) y 1) (px (+ 54 (floor w 2)) y 1)) (box 1 52 7 6 1) (box 2 42 22 26 1) (stamp 54 79 "22"))
(defsprite bouquet (stamp 23 60 "....11...22......" "..1111122221111.." ".11311222321131.." "1111122221111111." ".1122211111222.1." "..222131122322..." "...11111112221..." ".....33.33.......") (stamps 0 68 "33" "33" "322" "32" "3.2" "3"))

;;; Necklaces and what is at her throat share a palette: 1 and 2 are those of the one at her throat, 3 is the pendant's

(defsprite heart (stamps 3 44 "3" "3" "3") (stamps 1 47 ".3" "3") (stamp 29 49 "33.33" "33333" ".333." "..3.."))
(defsprite locket (stamps 4 43 "3" "3" "3" "3" "3" "3") (stamps 2 49 ".3" "3") (stamps 1 51 "3" "3") (stamps 0 53 "33" "333" "333" "33"))
(defsprite pearlstrand (stamps 0 45 "...1" ".1.." "1" "") (stamps 0 44 "....1") (stamps 0 46 "2.1"))
(defsprite choker (stamps 0 41 "111" "111") (stamps 0 43 "2"))
(defsprite neckbow (stamp 27 42 "11.....11." "1111.1111." "1121221211" "111.22.111" ".1..11..1." "...1..1..."))

;;; Earrings are colour 1, and what is on her wrists 2 and 3

(defsprite studs (stamps 11 33 "11" "11"))
(defsprite hoops (stamps 11 33 ".11." "1..1" "1..1" "1..1" ".11."))
(defsprite drops (stamps 11 33 ".1" ".1" "111" "111" ".1"))
(defsprite stars (stamps 11 32 ".1" ".1" "..1" ".111" "11111" ".111" ".1.1"))
(defsprite cherries (stamps 11 32 "..1" ".1.1" "11.11" "11.11"))
(defsprite hearts (stamps 11 33 "1.1" "111" "111" ".1"))
(defsprite beads (stamp 11 70 "23232" "32323"))
(defsprite bangles (stamp 11 66 "22222" "33333" "22222" "33333" "22222"))
(defsprite gloves (span 2 '(68 15 21) '(72 16 21) '(77 16 22) '(79 17 20)) (stamps 15 68 "333333"))
(defsprite mitts (span 2 '(68 15 21) '(72 16 21) '(75 16 21)) (stamps 15 68 "333333" "" "" ".3.3"))

;;; ---- tables of the drawings ----------------------------------------------------------------------------------------------------------------

(defun tile-bytes (canvas x y)
  "The 16 bytes of the tile whose corner is at X, Y, or NIL if nothing is in it."
  (let ((bytes nil) (any nil))
    (dotimes (j 8)
      (let ((low 0) (high 0))
        (dotimes (i 8)
          (let ((v (aref canvas (+ x i *margin* (* 96 (+ y j *margin*))))))
            (unless (= v 0) (setq any t))
            (setq low (+ (* 2 low) (logand v 1)) high (+ (* 2 high) (ash v -1)))))
        (push low bytes) (push high bytes)))
    (and any (nreverse bytes))))

(defun cloth-tiles (canvas)
  "The tiles that have something in them: the number of each and its bytes."
  (loop for n below 120 for bytes = (tile-bytes canvas (* 8 (mod n 8)) (* 8 (floor n 8))) when bytes append (cons n bytes)))

(defun without-sleeves (canvas)
  "What is left of a top under a coat, whose sleeves may be narrower."
  (let ((new (copy-seq canvas)))
    (loop for y from 40 below 80 do (loop for x from -16 below 80 unless (<= 22 x 41) do (setf (aref new (+ x *margin* (* 96 (+ y *margin*)))) 0)))
    new))

(defun drawing-name (piece list)
  "The drawing for PIECE: its own, or that of its cut."
  (cond ((art-of (first piece) list) (first piece)) ((art-of (cut-of piece) list) (cut-of piece))))

(defun top-p (piece) (string= (fourth piece) 'top))
;; First the drawings that have a name in the game, then the tops as they are under a coat.
(defparameter *cloth-list*
  (let ((all (reverse *cloth*)))
    (append all (loop for (name . canvas) in all
                      when (some (lambda (p) (and (top-p p) (string= (drawing-name p *cloth*) name))) *pieces*)
                      collect (cons (list name) (without-sleeves canvas))))))
(defun cloth-number (name) (or (position name *cloth-list* :key #'car :test (lambda (a b) (and (symbolp b) (string= a b)))) (error "No drawing of ~S" name)))
(defun inner-number (name) (or (position-if (lambda (d) (and (consp (car d)) (string= (caar d) name))) *cloth-list*) 0))
(defgbmacro cloth (name) (cloth-number name))

(defun in-tables (blocks size)
  "BLOCKS, lists of bytes, shared out to tables of at most SIZE bytes: the tables, and for each block the table and where it starts."
  (let ((tables (list nil)) (n 0) (places nil))
    (dolist (b blocks (list (mapcar (lambda (table) (apply #'append (reverse table))) (reverse tables)) (nreverse places)))
      (when (> (+ n (length b)) size) (push nil tables) (setq n 0))
      (push (list (1- (length tables)) n) places)
      (push b (car tables))
      (incf n (length b)))))

(defparameter *cloth-blocks* (mapcar (lambda (d) (cloth-tiles (cdr d))) *cloth-list*))
(defparameter *cloth-tables* (in-tables *cloth-blocks* 16000))
(defun nth-table (tables n) (or (nth n (first tables)) '(0)))
(when (> (length (first *cloth-tables*)) 4) (error "The clothes need ~D tables" (length (first *cloth-tables*))))
(defdata cloth-0 u8 (nth-table *cloth-tables* 0)) (defdata cloth-1 u8 (nth-table *cloth-tables* 1))
(defdata cloth-2 u8 (nth-table *cloth-tables* 2)) (defdata cloth-3 u8 (nth-table *cloth-tables* 3))
(defdata cloth-table u8 (mapcar #'first (second *cloth-tables*)))
(defdata cloth-start u16 (mapcar #'second (second *cloth-tables*)))
(defdata cloth-count u8 (mapcar (lambda (b) (floor (length b) 17)) *cloth-blocks*))
(defconst +most-layer+ (reduce #'max (mapcar #'length *cloth-blocks*)))

(defun sprite-cells (canvas)
  "CANVAS in cells of 8 by 16: where each is, from the corner of the margin, and its 32 bytes."
  (let ((cells nil))
    (flet ((ink (x y) (and (< x 96) (< y 152) (/= 0 (aref canvas (+ x (* 96 y)))))))
      (let ((y 0))
        (loop while (< y 152)
              do (if (loop for x below 96 thereis (ink x y))
                     (let ((x 0))
                       (loop while (< x 96)
                             do (if (loop for j below 16 thereis (ink x (+ y j)))
                                    (let ((bytes nil))
                                      (dotimes (j 16)
                                        (let ((low 0) (high 0))
                                          (dotimes (i 8)
                                            (let ((v (if (ink (+ x i) (+ y j)) (aref canvas (+ x i (* 96 (+ y j)))) 0)))
                                              (setq low (+ (* 2 low) (logand v 1)) high (+ (* 2 high) (ash v -1)))))
                                          (push low bytes) (push high bytes)))
                                      (push (list* x y (nreverse bytes)) cells)
                                      (incf x 8))
                                    (incf x)))
                       (incf y 16))
                     (incf y)))))
    (nreverse cells)))

(defparameter *sprite-list* (reverse *sprites*))
(defun sprite-number (name) (or (position name *sprite-list* :key #'car :test #'string=) (error "No sprites of ~S" name)))
(defgbmacro sprites-of (name) (sprite-number name))
(defparameter *sprite-cells* (mapcar (lambda (d) (sprite-cells (cdr d))) *sprite-list*))
(defparameter *sprite-tables* (in-tables (mapcar (lambda (cells) (apply #'append cells)) *sprite-cells*) 16000))
(when (> (length (first *sprite-tables*)) 1) (error "The sprites need more than one table"))
(defdata sprite-art u8 (nth-table *sprite-tables* 0))
(defdata sprite-start u16 (mapcar #'second (second *sprite-tables*)))
(defdata sprite-count u8 (mapcar #'length *sprite-cells*))

;; What each piece is drawn with; 255 is nothing
(defdata piece-cloth u8 (piece-table (lambda (p) (let ((d (drawing-name p *cloth*))) (if d (cloth-number d) 255))) 255))
(defdata piece-inner u8 (piece-table (lambda (p) (if (top-p p) (inner-number (drawing-name p *cloth*)) 255)) 255))
(defdata piece-sprite u8
  (piece-table (lambda (p) (let ((d (drawing-name p *sprites*)))
                             (cond ((and d (member (slot (fourth p)) '(7 8 9 10 11 12 13 14))) (sprite-number d))
                                   ((or (art-of (cut-of p) *cloth*) (art-of (first p) *cloth*) (string= (fourth p) 'face)) 255)
                                   (t (error "~S is not drawn" (first p))))))
               255))
