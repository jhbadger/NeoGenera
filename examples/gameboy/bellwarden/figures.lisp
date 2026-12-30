;;;; figures.lisp -- everybody who fights: 16 by 16 pixels on the field, and 32 by 32 in a fight.
;;;;
;;;; On the field a figure has three colors, ink, cloth and light, and the palette says whose side it is on.  In a fight it has two palettes
;;;; of its own, ink and two colors each.

(in-package :gb-user)

(defparameter *looks* '(wren odo tamsin perrin thale ilka gudrun levy bowman reaver plated outrider chanter husk captain regent king merle jory una hale hound slinger crow toller)) ; at most 32, which is what the sprites have room for
(defconst +looks+ (length *looks*))
(defun look (name) (or (position name *looks* :test #'same) (error "Nobody looks like ~S" name)))

;;; ---- on the field --------------------------------------------------------------------------------------------------------------------------------

(defparameter *heads*
  '((hair   "................" "................" ".....KKKKKK....." "....KKKKKKKK...." "...KKKKKKKKKK..." "...KKSKKSSKKK..." "...KSSSSSSSSK..." "...KSKSSSSKSK..." "...KSKSSSSKSK..." "....KSSSSSSK....")
    (long   "................" "................" ".....KKKKKK....." "....KCCCCCCK...." "...KCCCCCCCCK..." "...KCSCCSSCCK..." "...KCSSSSSSCK..." "...KCKSSSSKCK..." "...KCKSSSSKCK..." "...KCKSSSSKCK...")
    (beard  "................" ".....KKKKKK....." "....KSSSSSSK...." "...KSSSSSSSSK..." "...KSSSSSSSSK..." "...KSKSSSSKSK..." "...KSKSSSSKSK..." "...KKKKSSKKKK..." "...KKKKKKKKKK..." "....KKKKKKKK....")
    (hood   "................" "......KKKK......" ".....KCCCCK....." "....KCCCCCCK...." "...KCCCCCCCCK..." "...KCCKKKKCCK..." "...KCKSSSSKCK..." "...KCKKSSKKCK..." "...KCKKSSKKCK..." "....KCKSSKCK....")
    (helm   "................" "................" ".....KKKKKK....." "....KCCCCCCK...." "...KCSCCCCCCK..." "...KCSCCCCCCK..." "...KKKKKKKKKK..." "...KSKSSSSKSK..." "...KSKSSSSKSK..." "....KSSSSSSK....")
    (full   "......KCCK......" ".......KCCK....." ".....KKKKKK....." "....KSSSSSSK...." "...KSSSSSSSSK..." "...KSSSSSSSSK..." "...KKKKSSKKKK..." "...KSSKSSKSSK..." "...KSSKSSKSSK..." "....KSKSSKSK....")
    (horned "..K..........K.." ".KSK........KSK." ".KSSKKKKKKKKSSK." "..KKCCCCCCCCKK.." "...KCCCCCCCCK..." "...KKKKKKKKKK..." "...KSSSSSSSSK..." "...KSKSSSSKSK..." "...KSKSSSSKSK..." "....KKKKKKKK....")
    (crown  "....K..KK..K...." "...KSKKSSKKSK..." "...KSSSSSSSSK..." "...KKKKKKKKKK..." "...KCCCCCCCCK..." "...KCSCCSSCCK..." "...KCSSSSSSCK..." "...KCKSSSSKCK..." "...KCKSSSSKCK..." "...KCSSSSSSCK...")
    (ghost  "................" "......KKKK......" "....KKSSSSKK...." "...KSSSSSSSSK..." "..KSSSSSSSSSSK.." "..KSKKSSSSKKSK.." "..KSKKKSSKKKSK.." "..KSSKKSSKKSSK.." "..KSSSSSSSSSSK.." "...KSSSKKSSSK...")
    (void   "K..K..K..K..K..K" "KSKSK.KSSK.KSKSK" ".KSSSKSSSSKSSSK." "..KKKKKKKKKKKK.." "..KCCCCCCCCCCK.." "..KCKKKKKKKKCK.." "..KCKSSKKSSKCK.." "..KCKSSKKSSKCK.." "..KCKKKKKKKKCK.." "...KCKKSSKKCK...")))
(defparameter *bodies*
  '((tunic  "...KKCCCCCCKK..." "..KSKCCCCCCKSK.." "..KSKCCCCCCKSK.." "...KKKKKKKKKK..." "....KSSKKSSK...." "....KKKKKKKK....")
    (robe   "...KKCCSSCCKK..." "..KCKCCSSCCKCK.." "..KSKCCSSCCKSK.." "...KCCCSSCCCK..." "...KCCCSSCCCK..." "...KKKKKKKKKK...")
    (armor  "..KKKCCCCCCKKK.." ".KSSKCSSSSCKSSK." ".KSSKCSSSSCKSSK." "..KKKKCCCCKKKK.." "...KSSSKKSSSK..." "...KKKKKKKKKK...")
    (wisp   "..KSSSSSSSSSSK.." "..KSKSSSSSSKSK.." "...KKSSSSSSKK..." "....KSSKSSSK...." ".....KK.KSK....." ".........K......")))
(defparameter *held*                            ; drawn over the right side, from row 3 on, five wide
  '((hammer "KKKKK" "KSSSK" "KSSSK" "KKKKK" "..K.." "..K.." "..K.." "..K.." "..K.." "..K..")
    (spear  "..K.." ".KSK." ".KSK." "..K.." "..K.." "..K.." "..K.." "..K.." "..K.." "..K.." "..K..")
    (bow    ".KK.." ".KSK." "..KSK" "..KSK" "..KSK" "..KSK" "..KSK" ".KSK." ".KK..")
    (axe    ".KKKK" "KSSK." "KSSKK" "KSSK." ".KKKK" "...K." "...K." "...K." "...K." "...K.")
    (bell   "....." "....." "..K.." ".KSK." ".KSK." "KSSSK" "KKKKK" "..K..")
    (staff  ".KKK." "KSSSK" "KSCSK" "KSSSK" ".KKK." "..K.." "..K.." "..K.." "..K.." "..K.." "..K..")
    (sling  ".KKK." "KSSSK" "KSSSK" ".KKK." "..K.." ".K..." "..K.." "..K..")
    (sword  "..K.." ".KSK." ".KSK." ".KSK." ".KSK." ".KSK." "KKKKK" "..K..")))
(defparameter *shield* '("KKKKK" "KCSCK" "KSSSK" "KCSCK" "KCSCK" ".KCK." "..K.."))
(defparameter *stag*
  '("K.K..K.K........" ".KK..KK........." "..KKKK...KKKK..." "..KSSK..KKKKKK.." ".KSKSSK.KSSSSK.." ".KSSSSSKKSKSKK.." "..KKSSK.KSSSSK.." "...KSSKKKKKKK..." "...KSSSKCCCCSK.." "...KSSSKCCCCKSK."
    "...KSSSSKCCKSSSK" "...KSSSSSSSSSSSK" "....KSSSSSSSSSK." "....KSKKKKKKSK.." "....KSK....KSK.." "....KKK....KKK.."))
(defparameter *horse*
  '("................" "...K.....KKK...." "..KSKK..KCCCK..." ".KSSSSK.KCCCCK.." ".KSKSSSKKKKKKK.." ".KSSSSSKKSKSKK.." "..KKSSSKKSSSSK.." "...KSSSKKKKKK..." "...KSSSKCCCCSK.." "...KSSSKCCCCKSK."
    "...KSSSSKCCKSSSK" "...KSSSSSSSSSSSK" "....KSSSSSSSSSK." "....KSKKKKKKSK.." "....KSK....KSK.." "....KKK....KKK.."))

(defparameter *heron*                           ; with somebody on it
  '("........KKKK...." ".KK....KCCCCK..." "KSSK...KCSCCK..." "KKSKK..KSKSKK..." "..KSSK.KSSSSK..." "..KSSK..KKKK...." "...KSSKKCCCCKKK." "...KSSSKCCCCSSSK" "..KKSSSSKCCKSSSK" ".KSSSSSSSSSSSSK."
    "KSSSKSSSSSSSSK.." "KKK..KSSSSSSK..." "......KKKKKK...." ".......K..K....." ".......K..K....." "......KK.KK....."))
(defparameter *hound*
  '("................" "................" "................" ".K.K............" "KCKCK.........K." "KCCCCK.......KCK" "KSCCSCK......KCK" "KKCCCCKKKKKKKCCK" "KKKCCCCCCCCCCCK." ".KSSCCCCCCCCCCK."
    "..KKCCCCCCCCCCK." "....KCCSSSSCCCK." "....KCCKKKKKCCK." "...KCCKKCK.KCCK." "...KCK.KCK..KCCK" "...KK...KK...KK."))
(defparameter *crow*
  '("................" "KK............KK" "KCKK........KKCK" "KCCCK.KKKK.KCCCK" ".KCCCKCCCCKCCCK." ".KCCCKSCCSKCCCK." "..KCCKKSSKKCCK.." "..KCCCKSSKCCCK.." "...KCCCKKCCCK..." "....KCCCCCCK...."
    ".....KCCCCK....." "......KCCK......" ".....KKCCKK....." ".....K.KK.K....." "......K..K......" "................"))
(defparameter *toller*                          ; a bell that walks
  '("......KKKK......" ".....KS..SK....." "......KKKK......" "....KKCCCCKK...." "...KCSCCCCCCK..." "...KCSCCCCCCK..." "..KCSCKKKKCCCK.." "..KCSKSKKSKCCK.." ".KKCSCKKKKCCCKK." "KSKCSCCCCCCCCKSK"
    "KSKSSSSSSSSSSKSK" ".KKCCCCCCCCCCKK." "..KKKKKKKKKKKK.." "...KSSK..KSSK..." "...KSSK..KSSK..." "...KKKK..KKKK..."))
(defparameter *plain-colors* '(#\K #x181020 #\C #x808080 #\S #xF8F0D8))
(defun draw-rows (x y rows) (apply #'stamp x y *plain-colors* rows))
(defun small (name)
  (new-canvas 16 16)
  (case (look name)
    (4 (draw-rows 0 0 *stag*))
    (11 (draw-rows 0 0 *horse*))
    (17 (draw-rows 0 0 *heron*)) (21 (draw-rows 0 0 *hound*)) (23 (draw-rows 0 0 *crow*)) (24 (draw-rows 0 0 *toller*))
    (t (destructuring-bind (head body &optional held shield)
           (nth (look name) '((hair tunic hammer) (beard armor spear t) (long tunic bow) (hood robe bell) nil (long robe staff) (hair armor hammer)
                              (helm tunic spear) (hood tunic bow) (horned tunic axe) (full armor hammer t) nil (hood robe staff) (ghost wisp) (full tunic sword) (crown robe staff) (void robe) nil (hair tunic sword) (long wisp) (beard armor sword t) nil (horned robe sling) nil nil))
         (draw-rows 0 0 (cdr (assoc head *heads* :test #'same)))
         (draw-rows 0 10 (cdr (assoc body *bodies* :test #'same)))
         (when held (draw-rows 11 3 (cdr (assoc held *held* :test #'same))))
         (when shield (draw-rows 0 8 *shield*)))))
  *canvas*)
(defun small-frames (name)
  "Two frames; in the second everything above the feet is one pixel lower."
  (let* ((one (small name)) (two (copy-seq one)))
    (loop for y from 13 downto 1 do (dotimes (x 16) (setf (aref two (+ x (* 16 y))) (aref one (+ x (* 16 (1- y)))))))
    (dotimes (x 16) (setf (aref two x) nil))
    (list one two)))
(defparameter *small-frames* (mapcar #'small-frames *looks*))
(defdata small-tiles (array u8 +looks+ 128)          ; in the order of sprites that are 16 pixels high
  (loop for frames in *small-frames*
        append (loop for canvas in frames
                     append (progn (setq *canvas* canvas *wide* 16 *high* 16)
                                   (loop for (x y) in '((0 0) (0 8) (8 0) (8 8)) append (tile-bytes x y '(nil #x181020 #x808080 #xF8F0D8)))))))

;;; ---- in a fight ----------------------------------------------------------------------------------------------------------------------------------
;;; They face right.  POSE is 0 before the blow and 1 in it.

(defparameter *fighters* nil)                   ; (palettes canvas canvas)
(defvar *pose* 0)
(defvar +fighter-ink+ #x181020)
(defun lean () (if (= *pose* 1) 3 0))
(defun fighter-weapon (kind metal wood)
  (let ((strike (= *pose* 1)) (i +fighter-ink+))
    (declare (ignorable i))
    (case (position kind '(hammer spear bow axe bell staff sword sling) :test #'same)
      (0 (if strike (progn (line wood 18 18 27 20 2) (box metal 25 15 6 11) (box i 27 15 1 11)) (progn (line wood 10 17 6 6 2) (box metal 0 2 11 6) (box i 3 2 1 6))))
      (1 (if strike (progn (line wood 6 18 27 18) (line wood 6 19 27 19) (poly metal 26 15 31 18 31 19 26 22)) (progn (line wood 4 24 24 6) (line wood 4 25 24 7) (poly metal 22 3 28 1 26 8))))
      (2 (path wood 2 23 7 27 11 27 21 23 26) (if strike (path metal 1 23 7 23 26) (progn (path metal 1 23 7 15 17 23 26) (line metal 15 17 30 17) (box metal 29 16 2 3))))
      (3 (if strike (progn (line wood 17 17 28 21 2) (poly metal 24 14 31 15 31 25 26 26)) (progn (line wood 11 18 7 4 2) (poly metal 0 2 8 1 8 11 1 11))))
      (4 (let ((x (if strike 26 21)) (y (if strike 9 17))) (box wood (- x 1) (- y 3) 3 3) (oval metal x (+ y 2) 3 3) (box metal (- x 4) (+ y 4) 9 2) (ink-dot x (+ y 7) wood)))
      (5 (let ((x (if strike 25 21)) (y (if strike 5 8))) (line wood x y x 29 2) (oval metal (+ x 0.5) (- y 1) 3.4) (ink-dot x (- y 2) #xFFFFFF) (ink-dot (+ x 1) (- y 2) #xFFFFFF)))
      (6 (if strike (progn (line metal 18 18 31 16 2) (box wood 18 16 2 6)) (progn (line metal 20 18 26 3 2) (line wood 17 17 23 20))))
      (7 (if strike (progn (line wood 18 18 28 12) (oval metal 28 12 2.4)) (progn (path wood 1 20 18 23 8 17 2) (oval metal 17 3 2.6)))))))

(defun fighter (&key (cloth #x3860C0) (trim #xF0C050) (skin #xF0C098) (metal #xD0D8E0) (hair #x704028) (head 'hair) (body 'tunic) weapon shield mount)
  "Draw one with its middle a little left of the middle, so that there is room to strike."
  (let* ((d (lean)) (x (+ 13 d)) (up (if mount -5 0)) (feet (if mount 25 30)) (i #x181020))
    (when (eq mount :heron)
      (let ((w (if (= *pose* 1) 7 -9)))
        (poly metal (+ 2 d) 21 (+ 14 d) 17 (+ 20 d) 22 (+ 12 d) 27) (poly metal (+ 18 d) 22 (+ 22 d) 12 (+ 25 d) 13 (+ 23 d) 25) (oval metal (+ 25 d) 11 3 2.4) (line trim (+ 27 d) 11 (min 31 (+ 31 d)) 12 1) (line i (+ 22 d) 9 (+ 19 d) 8)
        (poly skin (+ 5 d) 21 (+ 12 d) 20 (+ 6 d) (+ 21 w) (+ 1 d) (+ 20 w)) (ink-dot (+ 25 d) 11 i)
        (line trim (+ 9 d) 26 (+ 6 d) 31) (line trim (+ 12 d) 26 (+ 10 d) 31) (setq skin #xF0C098)))
    (when (member mount '(:stag :horse))
      (let ((coat (if (eq mount :stag) #xA87040 #x906850)))
        (oval coat (+ 13 d) 23 9 4.4) (poly coat (+ 18 d) 24 (+ 22 d) 12 (+ 27 d) 13 (+ 23 d) 25) (oval coat (+ 26 d) 13 4 2.6)
        (loop for (a b) in (if (= *pose* 1) '((3 30) (9 29) (22 28) (27 27)) '((5 30) (9 30) (18 30) (21 30))) for from in '(6 9 18 20) do (line coat (+ from d) 24 (min 30 (+ a d)) b 2))
        (ink-dot (+ 26 d) 12 i) (line coat (+ 4 d) 20 (+ 1 d) 25 2)
        (if (eq mount :stag) (progn (path trim 1 (+ 24 d) 10 (+ 22 d) 3) (path trim 1 (+ 23 d) 7 (+ 27 d) 3) (path trim 1 (+ 23 d) 6 (+ 19 d) 4)) (path hair 2 (+ 18 d) 20 (+ 21 d) 12))))
    ;; legs and body
    (case (position body '(tunic robe armor wisp beast bird walker) :test #'same)
      (0 (unless mount (if (= *pose* 1) (progn (line hair (- x 2) 24 (- x 7) 30 3) (line hair (+ x 1) 24 (+ x 5) 29 3)) (progn (box hair (- x 5) 24 4 7) (box hair (+ x 1) 24 4 7))))
       (poly cloth (- x 5) (+ 15 up) (+ x 5) (+ 15 up) (+ x 6) (+ 25 up) (- x 6) (+ 25 up)) (box trim (- x 6) (+ 22 up) 13 2))
      (1 (poly cloth (- x 4) (+ 14 up) (+ x 4) (+ 14 up) (+ x 8) feet (- x 9) feet) (box trim (- x 1) (+ 15 up) 2 (- 15 up up)) (box trim (- x 8) (- feet 1) 16 1))
      (2 (unless mount (box metal (- x 7) 24 5 7) (box metal (+ x 1) 24 5 7))
       (oval metal (- x 0.5) (+ 20 up) 8 6.4) (box cloth (- x 3) (+ 16 up) 6 9) (oval metal (- x 7) (+ 16 up) 3.6 3) (oval metal (+ x 6) (+ 16 up) 3.6 3) (box trim (- x 6) (+ 24 up) 12 1))
      ;; those that are no people have everything here
      (4 (oval cloth (+ 12 d) 20 9 4.6) (poly cloth (+ 17 d) 20 (+ 20 d) 11 (+ 26 d) 12 (+ 21 d) 23) (oval cloth (+ 24 d) 13 4.4 3.4) (poly cloth (+ 26 d) 11 (min 31 (+ 31 d)) 14 (+ 27 d) 17) (poly hair (+ 20 d) 11 (+ 20 d) 5 (+ 24 d) 10)
         (loop for (a b) in (if (= *pose* 1) '((1 29) (6 30) (23 28) (28 26)) '((4 30) (8 30) (16 30) (20 30))) for from in '(5 8 16 18) do (line cloth (+ from d) 22 (min 29 (+ a d)) b 2))
         (path cloth 2 (+ 4 d) 18 d 13 1 9) (box trim (+ 16 d) 14 5 2) (box #xF8F0C0 (+ 25 d) 12 2 1) (when (= *pose* 1) (line #xFFFFFF (+ 26 d) 17 30 17)))
      (5 (let ((w (if (= *pose* 1) 8 -8)))
           (poly cloth (- x 3) 16 (- x 11) (+ 14 w) (- x 5) (+ 13 w) (+ x 1) 14) (poly cloth (+ x 3) 16 (+ x 11) (+ 14 w) (+ x 5) (+ 13 w) (- x 1) 14)
           (poly hair (- x 3) 17 (- x 9) (+ 15 w) (- x 4) (+ 14 w)) (oval cloth x 17 5 7) (oval cloth (+ x 2) 9 4.4 4) (poly trim (+ x 5) 8 (+ x 11) 11 (+ x 5) 12) (box #xF8F0C0 (+ x 3) 8 2 2)
           (poly cloth (- x 3) 22 (+ x 2) 22 (- x 3) 30 (- x 7) 29) (line trim x 24 (+ x 2) 29) (line trim (+ x 3) 23 (+ x 6) 28)))
      (6 (box hair (- x 6) 25 4 6) (box hair (+ x 2) 25 4 6) (oval hair x 3 3 2.6) (box cloth (- x 5) 5 11 4) (poly cloth (- x 5) 8 (+ x 5) 8 (+ x 9) 24 (- x 9) 24) (box trim (- x 8) 20 17 2) (box trim (- x 9) 25 19 1) (box i (- x 2) 11 9 5) (box trim x 13 2 2) (box trim (+ x 4) 13 2 2) (line #xF8F0C0 (- x 4) 9 (- x 6) 19)
         (if (= *pose* 1) (progn (line hair (+ x 6) 17 (min 28 (+ x 12)) 13 3) (oval hair 27 13 3)) (progn (line hair (+ x 7) 15 (+ x 11) 21 3) (oval hair (+ x 11) 23 3))))
      (t (poly cloth (- x 7) 12 (+ x 7) 12 (+ x 4) 24 (- x 9) 30 (- x 5) 22) (poly trim (- x 2) 15 (+ x 3) 15 (- x 1) 24)))
    ;; head
    (when head (let ((y (+ 9 up)))
      (case (position head '(hair long beard hood helm full horned crown ghost void) :test #'same)
        (0 (oval hair x (- y 1) 6 5.6) (oval skin (+ x 1) (+ y 1) 4.6 4.4) (box hair (- x 4) (- y 4) 9 3))
        (1 (poly hair (- x 6) (- y 2) (+ x 2) (- y 2) (- x 2) (+ y 11) (- x 8) (+ y 9)) (oval hair x (- y 1) 6 5.6) (oval skin (+ x 1) (+ y 1) 4.6 4.4) (box hair (- x 4) (- y 4) 8 3))
        (2 (oval skin x (- y 1) 5.4 5.4) (poly hair (- x 4) (+ y 1) (+ x 6) (+ y 1) (+ x 4) (+ y 8) (- x 1) (+ y 7)))
        (3 (poly cloth (- x 7) (+ y 6) (- x 6) (- y 3) (- x 1) (- y 8) (+ x 5) (- y 4) (+ x 6) (+ y 6)) (oval skin (+ x 2) (+ y 1) 3.4 4))
        (4 (oval skin (+ x 1) (+ y 1) 4.6 4.4) (oval metal x (- y 2) 6 4) (box metal (- x 6) (- y 1) 13 2))
        (5 (oval metal x y 6 6) (box i (+ x 1) (- y 1) 6 2) (loop for a from 1 to 5 by 2 do (ink-dot (+ x a) (+ y 3) i)) (path trim 2 (- x 1) (- y 7) (- x 6) (- y 8) (- x 8) (- y 4)))
        (6 (oval skin (+ x 1) (+ y 1) 4.6 4.4) (oval metal x (- y 2) 6 4) (path trim 2 (- x 5) (- y 4) (- x 8) (- y 8)) (path trim 2 (+ x 4) (- y 4) (+ x 7) (- y 8)) (poly hair (- x 1) (+ y 2) (+ x 6) (+ y 2) (+ x 3) (+ y 7)))
        (7 (poly hair (- x 6) (- y 2) (+ x 2) (- y 2) (- x 2) (+ y 9) (- x 8) (+ y 9)) (oval hair x (- y 1) 6 5.6) (oval skin (+ x 1) (+ y 1) 4.6 4.4) (box trim (- x 5) (- y 5) 11 2) (loop for a in '(-5 -1 3) do (box trim (+ x a) (- y 8) 2 3)))
        (8 (oval cloth x y 7 7.4) (oval i (- x 1) y 1.6 2.4) (oval i (+ x 4) y 1.6 2.4) (box i (+ x 1) (+ y 4) 2 2))
        (t (oval cloth x y 7.6 7.4) (oval i (+ x 1) (+ y 1) 5 5) (box trim (- x 1) y 2 2) (box trim (+ x 3) y 2 2) (loop for a in '(-6 -2 2 5) for h in '(4 6 5 3) do (poly trim (+ x a) (- y 5) (+ x a 1) (- y 6 h) (+ x a 2) (- y 5)))))
      (unless (member head '(full ghost void) :test #'same) (box i (+ x 2) y 1 2) (box i (+ x 5) y 1 2))))
    (when weapon (fighter-weapon weapon metal (if (eq (car (last (list weapon))) 'bell) trim hair)))
    (when shield (poly cloth (- x 9) 15 (- x 1) 15 (- x 1) 23 (- x 5) 28 (- x 9) 23) (path trim 1 (- x 5) 16 (- x 5) 26) (path trim 1 (- x 8) 19 (- x 2) 19))
    (unless (member body '(wisp beast bird walker) :test #'same)
      (if (= *pose* 1) (progn (line cloth (+ x 3) (+ 17 up) (+ x 6) (+ 18 up) 3) (box skin (min 28 (+ x 7)) (+ 18 up) 3 3)) (box skin (+ x 5) (+ 18 up) 3 3)))
    (inked)))

(defparameter *fighter-looks*
  '((:cloth #x3868C8 :trim #xF0C050 :hair #x803820 :weapon hammer)
    (:cloth #x3868C8 :trim #xF0C050 :hair #xA8A8A8 :head beard :body armor :weapon spear :shield t)
    (:cloth #x30A090 :trim #xF0C050 :hair #xD07828 :head long :weapon bow)
    (:cloth #xE8E0D0 :trim #x4878C8 :hair #x503830 :head hood :body robe :weapon bell :metal #xF0C050)
    (:cloth #x388848 :trim #xE8D8A8 :hair #x302820 :mount :stag :weapon spear)
    (:cloth #x7048B8 :trim #x90E8F0 :hair #xE8E0F8 :head long :body robe :weapon staff :metal #x90E8F0)
    (:cloth #xB06030 :trim #xF0C050 :hair #x281818 :skin #xA86840 :body armor :weapon hammer :metal #xB8B0A8)
    (:cloth #xB83838 :trim #xE8D0A0 :hair #x584030 :head helm :weapon spear)
    (:cloth #xA03848 :trim #xE8D0A0 :hair #x704828 :head hood :weapon bow)
    (:cloth #xB84028 :trim #xF0E0B0 :hair #x401818 :head horned :weapon axe)
    (:cloth #xA02838 :trim #xF0C050 :hair #x504040 :head full :body armor :weapon hammer :shield t)
    (:cloth #xB83838 :trim #xE8D0A0 :hair #x302018 :head helm :weapon sword :mount :horse)
    (:cloth #x883060 :trim #xF0A0C0 :hair #x402030 :head hood :body robe :weapon staff :metal #xF0A0C0)
    (:cloth #xC8E0E0 :trim #x7898A8 :skin #xC8E0E0 :hair #x7898A8 :head ghost :body wisp)
    (:cloth #x583080 :trim #xF0C050 :hair #x403030 :head full :body armor :weapon sword)
    (:cloth #x781838 :trim #xF8D860 :hair #xD8D0D8 :head crown :body robe :weapon staff :metal #xF8D860)
    (:cloth #x384868 :trim #xE8F8F8 :skin #xE8F8F8 :hair #x384868 :head void :body robe)
    (:cloth #xE0A038 :trim #xE0A038 :hair #xE0A038 :head hair :mount :heron :weapon spear :metal #xE0E8F8 :skin #xE0E8F8)
    (:cloth #x607890 :trim #xE8D8B0 :hair #xB87830 :weapon sword)
    (:cloth #xD8E8F8 :trim #x70A8D8 :skin #xD8E8F8 :hair #x8098C8 :head long :body wisp)
    (:cloth #x905828 :trim #xF0C050 :hair #xF0F0F0 :head beard :body armor :weapon sword :shield t :metal #x98A0B0)
    (:cloth #x685050 :trim #xE04838 :hair #x483030 :head nil :body beast)
    (:cloth #x887038 :trim #xE8D0A0 :hair #x503820 :head horned :body robe :weapon sling :metal #xA8A098)
    (:cloth #x484058 :trim #xE8B040 :hair #x302840 :head nil :body bird)
    (:cloth #xB07838 :trim #xF0C868 :hair #x806050 :head nil :body walker)))
(defun two-palettes (canvases)
  "Two palettes of two colors and the ink for all of a fighter's sprites."
  (let ((heaps nil))
    (dolist (c canvases)
      (setq *canvas* c *wide* 32 *high* 32)
      (loop for (x y) in '((0 0) (8 0) (16 0) (24 0) (0 16) (8 16) (16 16) (24 16))
            do (let ((h (remove +fighter-ink+ (add-heaps (tile-heap x y) (tile-heap x (+ y 8))) :key #'car))) (when h (push h heaps)))))
    (mapcar (lambda (p) (append p (loop repeat (- 2 (length p)) collect (car p)))) (let ((p (find-palettes heaps 2 2))) (if (cdr p) p (list (car p) (car p)))))))
(setq *fighters*
      (loop for spec in *fighter-looks*
            collect (let ((canvases (loop for *pose* from 0 to 1 collect (progn (new-canvas 32 32) (apply #'fighter spec) *canvas*))))
                      (cons (two-palettes canvases) canvases))))
(defparameter *fighter-tables*                  ; the bytes of the sprites, each of 8 by 16, and of each its palette, or 2 if it is empty
  (loop for (palettes . canvases) in *fighters*
        collect (let ((bytes nil) (which nil) (inks (mapcar (lambda (p) (list* nil +fighter-ink+ p)) palettes)))
                  (dolist (c canvases)
                    (setq *canvas* c *wide* 32 *high* 32)
                    (loop for (x y) in '((0 0) (8 0) (16 0) (24 0) (0 16) (8 16) (16 16) (24 16))
                          do (let* ((heap (add-heaps (tile-heap x y) (tile-heap x (+ y 8)))) (n (best-palette heap (mapcar #'cdr inks))))
                               (push (if heap n 2) which) (push (append (tile-bytes x y (nth n inks)) (tile-bytes x (+ y 8) (nth n inks))) bytes))))
                  (list (flat (nreverse bytes)) (nreverse which)))))
(defdata fighter-tiles u8 (flat (mapcar #'first *fighter-tables*))) ; 512 bytes each
(defdata fighter-cells (array u8 +looks+ 16) (flat (mapcar #'second *fighter-tables*)))
(defdata fighter-colors (array u8 +looks+ 16)
  (loop for (palettes) in *fighters* append (loop for p in palettes append (apply #'color-bytes "#000000" (mapcar #'rgb-list (cons +fighter-ink+ p))))))
