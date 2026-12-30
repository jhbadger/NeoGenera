;;;; faces.lisp -- those who speak, 40 by 40 pixels each, and the pictures behind them, 160 by 88.

(in-package :gb-user)

(defparameter *faces* nil)                      ; (name . canvas)

(defun face (&key (back #x384878) (skin #xF0C098) (shadow #xC88868) (hair #x803820) (gleam #xB86038) (eyes #x283050) (cloth #x3868C8) (trim #xF0C050) (style 'short) (mood 'calm) extra)
  (let ((ink #x181020))
    (new-canvas 40 40 back)
    ;; what hangs behind
    (case (position style '(long hood) :test #'same)
      (0 (oval ink 20 19 14 16) (poly ink 6 18 34 18 36 40 4 40) (oval hair 20 19 13 15) (poly hair 7 18 33 18 35 40 5 40))
      (1 (oval ink 20 20 15.4 18) (oval cloth 20 20 14.4 17)))
    ;; shoulders and neck
    (poly ink 2 40 5 33 14 29 26 29 35 33 38 40) (poly cloth 3 40 6 34 14 30 26 30 34 34 37 40)
    (box shadow 16 26 8 7) (poly trim 12 31 20 38 28 31 28 33 20 40 12 33)
    ;; the head
    (oval ink 20 18 10.6 12.4) (oval skin 20 18 9.6 11.4) (oval ink 9.5 19 2 3) (oval skin 9.8 19 1.4 2.2) (oval ink 30.5 19 2 3) (oval skin 30.2 19 1.4 2.2)
    (poly shadow 26 20 29 20 25 28 20 29 24 26) (oval shadow 12.5 23 1.5 1)
    ;; eyes, brows, nose, mouth
    (loop for x in '(14 23)
          do (box #xFFFFFF x 17 4 3) (box eyes (+ x 1) 17 2 3) (box ink x 16 4 1))
    (case (position mood '(calm stern sly sad glad) :test #'same)
      (0 (box hair 14 14 4 1) (box hair 23 14 4 1) (box shadow 18 25 5 1))
      (1 (line hair 13 13 17 15) (line hair 27 13 23 15) (box ink 17 25 6 1))
      (2 (line hair 13 14 17 14) (line hair 23 13 27 12) (path ink 1 17 25 21 25 24 23))
      (3 (line hair 13 15 17 13) (line hair 23 13 27 15) (path shadow 1 17 26 20 25 23 26))
      (4 (box hair 14 13 4 1) (box hair 23 13 4 1) (path ink 1 16 24 18 26 22 26 24 24) (box #xFFFFFF 18 25 5 1)))
    (box shadow 20 21 2 2)
    ;; hair in front
    (case (position style '(short long hood bald helm beard crown veil braid) :test #'same)
      (0 (poly ink 8 19 8 9 14 3 25 3 31 8 32 18 29 13 22 11 12 13) (poly hair 9 17 9 10 14 4 25 4 30 9 31 15 28 12 22 9 12 11) (line gleam 14 6 22 5 1) (line gleam 12 8 16 7))
      (1 (poly ink 8 24 8 9 14 3 25 3 31 8 32 24 29 14 18 9 12 13) (poly hair 9 23 9 10 14 4 25 4 30 9 31 23 29 12 18 8 11 12) (line gleam 14 6 23 5) (line gleam 8 28 8 38 2) (line gleam 32 28 32 38 2))
      (2 (poly ink 7 26 8 9 20 2 32 9 33 26 29 13 20 8 11 13) (poly cloth 7 24 9 9 20 3 31 9 32 24 29 11 20 6 11 11) (line trim 11 11 20 6) (line trim 20 6 29 11))
      (3 (oval gleam 16 10 3 1.5) (box hair 9 16 2 6) (box hair 29 16 2 6))
      (4 (poly ink 7 17 8 8 20 2 32 8 33 17) (poly trim 8 15 9 8 20 3 31 8 32 15) (box ink 7 15 26 2) (box gleam 19 3 3 12) (line #xFFFFFF 11 9 16 6))
      (5 (poly ink 8 19 9 8 20 4 31 8 32 19 28 12 12 12) (poly hair 9 17 10 8 20 5 30 8 31 17 28 11 12 11) (poly ink 10 21 15 23 25 23 30 21 27 33 20 37 13 33) (poly hair 11 23 15 24 25 24 29 23 26 32 20 36 14 32) (box ink 17 26 7 1) (line gleam 15 29 18 33) (line gleam 22 28 21 33))
      (6 (poly ink 8 24 8 9 14 3 25 3 31 8 32 24 29 12 20 9 11 12) (poly hair 9 23 9 10 14 4 25 4 30 9 31 23 29 11 20 8 11 11) (box ink 9 5 22 5) (box trim 10 6 20 3) (loop for x in '(10 15 20 25) do (poly ink (- x 1) 6 (+ x 2) 0 (+ x 5) 6) (poly trim x 6 (+ x 2) 1 (+ x 4) 6)) (box #xC83850 19 6 3 3) (line gleam 9 24 8 36 2) (line gleam 31 24 32 36 2))
      (7 (poly ink 6 40 7 10 20 2 33 10 34 40 30 30 30 13 20 8 10 13 10 30) (poly hair 7 38 8 11 20 3 32 11 33 38 31 28 31 12 20 7 9 12 9 28))
      (8 (poly ink 8 19 8 9 14 3 25 3 31 8 32 18 27 10 20 12 12 11) (poly hair 9 17 9 10 14 4 25 4 30 9 31 15 27 9 20 10 12 10) (line gleam 14 6 24 5) (loop for y from 20 to 34 by 5 do (oval ink 32 y 3 3) (oval hair 32 y 2 2.2))))
    (when extra (funcall extra))
    *canvas*))
(defmacro defface (name &rest arguments) `(setq *faces* (append *faces* (list (cons ',name (face ,@arguments))))))

(defface wren :extra (lambda () (path #xF0C050 1 14 33 20 36) (oval #xF0C050 20 37 2)))
(defface odo :hair #xA8A8B0 :gleam #xD8D8E0 :style 'beard :mood 'stern :trim #xF0C050 :extra (lambda () (line #xC88868 13 12 17 15)))
(defface tamsin :hair #xD07828 :gleam #xF0B050 :cloth #x30A090 :mood 'sly :style 'long :eyes #x208060)
(defface perrin :hair #x503830 :gleam #x785848 :cloth #xE8E0D0 :trim #x4878C8 :style 'hood :eyes #x604028 :extra (lambda () (box #x4878C8 15 27 11 3) (box #x305090 15 29 11 1)))
(defface thale :hair #x302820 :gleam #x584838 :cloth #x388848 :trim #xE8D8A8 :skin #xD8A078 :shadow #xA87050 :mood 'stern :style 'braid :extra (lambda () (line #xE8D8A8 12 21 15 23)))
(defface ilka :hair #xE0D8F0 :gleam #xFFFFFF :cloth #x7048B8 :trim #x90E8F0 :style 'long :eyes #x7048B8 :mood 'sad)
(defface gudrun :hair #x281818 :gleam #x584040 :skin #xA86840 :shadow #x784028 :cloth #xB06030 :trim #xF0C050 :style 'short :mood 'glad :extra (lambda () (box #x584040 9 9 23 3) (oval #x181020 15 10 3.6 3) (oval #x90E8F0 15 10 2.4 1.8) (oval #x181020 25 10 3.6 3) (oval #x90E8F0 25 10 2.4 1.8)))
(defface tace :hair #xD8D8E0 :gleam #xFFFFFF :cloth #x586898 :trim #xF0C050 :style 'veil :eyes #x486080 :extra (lambda () (line #xC88868 13 21 16 22) (line #xC88868 25 21 28 21)))
(defface pell :back #x682838 :hair #x584030 :trim #xA8B0B8 :gleam #xD8E0E8 :cloth #xB83838 :style 'helm :mood 'sly)
(defface maddock :back #x682838 :hair #x383030 :gleam #x605050 :cloth #x902840 :trim #xE8D0A0 :style 'bald :mood 'stern :shadow #xB87058 :extra (lambda () (path #x383030 2 15 24 20 23 25 24)))
(defface crail :back #x682838 :hair #x703018 :gleam #xA85028 :cloth #x685038 :trim #xE8E0D0 :style 'beard :mood 'stern :extra (lambda () (line #xB83838 25 14 28 24)))
(defface dray :back #x682838 :skin #xE0A088 :shadow #xB06850 :hair #x302020 :gleam #xF8D0B8 :cloth #x484048 :trim #xF07020 :style 'bald :mood 'glad :extra (lambda () (box #x181020 12 16 17 1) (box #x181020 22 15 7 6)))
(defface abbot :back #x284050 :skin #xB8D0D0 :shadow #x7898A8 :hair #x486878 :cloth #x385060 :trim #xC8E0E0 :eyes #xE8F8F8 :style 'hood :mood 'sad :extra (lambda () (box #x182028 14 17 4 3) (box #x182028 23 17 4 3) (box #xE8F8F8 15 18 2 1) (box #xE8F8F8 24 18 2 1)))
(defface coyle :back #x682838 :hair #xC8C0D0 :gleam #xF0E8F0 :cloth #x781838 :trim #xF8D860 :style 'crown :mood 'stern :eyes #x781838)
(defface king :back #x101828 :skin #x203048 :shadow #x182438 :hair #xE8F8F8 :gleam #x90A8B8 :cloth #x384868 :trim #xE8F8F8 :style 'hood :eyes #xE8F8F8
  :extra (lambda () (box #x203048 11 14 18 14) (loop for x in '(14 23) do (box #xE8F8F8 x 17 4 2)) (loop for x in '(6 12 18 24 30) for h in '(9 6 4 6 9) do (poly #xE8F8F8 x (+ h 5) (+ x 2) (- h 5) (+ x 4) (+ h 5)))))
(defface soldier :back #x682838 :hair #x584030 :trim #x909CA8 :gleam #xC0C8D0 :cloth #xB83838 :style 'helm)
(defface merle :skin #xE8A878 :shadow #xB87848 :hair #xE8C060 :gleam #xFFF0A0 :cloth #xE0A038 :trim #xF8F0D8 :style 'short :mood 'glad :extra (lambda () (path #xD8E0F0 2 9 12 4 6) (path #xFFFFFF 1 10 11 6 4)))
(defface jory :skin #xF0C8A0 :hair #xB87830 :gleam #xE0A860 :cloth #x607890 :trim #xE8D8B0 :style 'short :mood 'sad :eyes #x406040 :extra (lambda () (loop for (x y) in '((13 21) (15 22) (25 22) (27 21)) do (ink-dot x y #xB87830))))
(defface una :back #x283858 :skin #xD0E0F0 :shadow #x90A8C8 :hair #x8098C8 :gleam #xE8F8FF :cloth #x98B0D8 :trim #xF0F8FF :eyes #x7048B8 :style 'long :mood 'calm)
(defface hale :skin #xC89068 :shadow #x986040 :hair #xF0F0F0 :gleam #xC0C8D0 :cloth #x905828 :trim #xF0C050 :style 'beard :mood 'calm :extra (lambda () (line #x986040 25 11 28 22)))
(defface skerry :back #x682838 :skin #xC88860 :shadow #x986040 :hair #x201818 :gleam #x605050 :cloth #x285868 :trim #xE8D0A0 :style 'long :mood 'sly :extra (lambda () (box #x181020 21 15 8 6) (line #x181020 9 11 22 15) (line #x181020 28 15 31 13)))
(defface hobb :back #x682838 :skin #xE8A890 :shadow #xB87868 :hair #x908070 :gleam #xC0B0A0 :cloth #x683028 :trim #xF0C050 :style 'helm :mood 'stern :extra (lambda () (box #x181020 14 24 13 2) (box #x908070 15 24 11 1)))
(defface yarrow :back #x682838 :skin #xF0D0B8 :shadow #xC89080 :hair #xB84828 :gleam #xF08850 :cloth #x485870 :trim #xE8F0F8 :style 'hood :mood 'stern :eyes #x208060)
(defface cantor :back #x284050 :skin #xB8D0D0 :shadow #x7898A8 :hair #x486878 :gleam #xE8F8F8 :cloth #x503860 :trim #xC8E0E0 :style 'bald :mood 'sad :extra (lambda () (box #x182028 14 17 4 3) (box #x182028 23 17 4 3) (oval #x182028 20 26 3 3)))
(defface vane :back #x682838 :skin #xE0B090 :shadow #xA87858 :hair #x606878 :gleam #xA0A8B8 :cloth #xA02030 :trim #xF8D860 :style 'short :mood 'stern :extra (lambda () (box #x181020 15 23 11 2) (box #x606878 16 23 9 1)))
(defface ashlar :back #x682838 :skin #xF0C098 :shadow #xC08058 :hair #x484048 :gleam #x807880 :cloth #x585060 :trim #xF07020 :style 'veil :mood 'sly :extra (lambda () (oval #x181020 25 18 4 4) (oval #xF8D860 25 18 2.6 2.6)))
(defface echo :back #x101828 :skin #xC8E0E0 :shadow #x7898A8 :hair #x7898A8 :gleam #xE8F8F8 :cloth #x90A8B8 :trim #xE8F8F8 :eyes #x101828 :mood 'glad)

(defconst +faces+ (length *faces*))
(defun face-number (name) (or (position name *faces* :key #'car :test #'same) (error "~S has no face" name)))
(defparameter *face-tables*
  (loop for (nil . canvas) in *faces*
        collect (progn (setq *canvas* canvas *wide* 40 *high* 40)
                       (let ((palettes (some-palettes (picture-heaps 40 40) 3)))
                         (cons palettes (cut canvas 40 40 palettes))))))
(defdata face-tiles u8 (flat (mapcar #'second *face-tables*))) ; 400 bytes each
(defdata face-cells (array u8 +faces+ 25) (flat (mapcar (lambda (f) (mapcar (lambda (n) (+ n 5)) (third f))) *face-tables*)))
(defdata face-colors (array u8 +faces+ 24) (flat (mapcar (lambda (f) (palette-bytes (first f))) *face-tables*)))

;;; ---- places --------------------------------------------------------------------------------------------------------------------------------------

(defparameter *views* nil)
(defmacro defview (name &rest body) `(progn (new-canvas 160 88 0) (setq *seed* 1) ,@body (setq *views* (append *views* (list (cons ',name *canvas*))))))
(defun big-bell (x y size metal dark light &optional (ink #x181020))
  "A bell whose crown is at X, Y."
  (flet ((shape (c grow)
           (loop for j from (- grow) to (+ size grow)
                 do (let* ((part (/ (max 0 (min j size)) (float size))) (half (+ grow (* size (+ 0.22 (* 0.2 part) (* 0.28 (expt part 5)))))))
                      (when (< part 0.12) (setq half (- half (* size 0.08))))
                      (box c (round (- x half)) (+ y j) (round (* 2 half)) 1)))))
    (oval ink x (- y 2) (* size 0.12) (* size 0.12)) (oval ink x (+ y size 1) (* size 0.13) (* size 0.13))
    (shape ink 1) (shape metal 0)
    (loop for j from 2 below size do (let* ((part (/ j (float size))) (half (* size (+ 0.22 (* 0.2 part) (* 0.28 (expt part 5)))))) (box dark (round (+ x (* half 0.45))) (+ y j) (round (* half 0.5)) 1) (box light (round (- x (* half 0.6))) (+ y j) (max 1 (round (* size 0.05))) 1)))
    (box dark (round (- x (* size 0.42))) (+ y (round (* size 0.72))) (round (* size 0.84)) 1) (box dark (round (- x (* size 0.36))) (+ y (round (* size 0.3))) (round (* size 0.7)) 1)))
(defun cottage (x y w wall roof lit)
  (box wall x y w 18) (poly roof (- x 3) y (+ x 3) (- y 11) (+ x w -4) (- y 11) (+ x w 2) y) (box lit (+ x 4) (+ y 5) 4 5) (box lit (+ x w -8) (+ y 5) 4 5) (box roof (+ x (floor w 2) -2) (+ y 7) 5 11))

(defview village
  (blend 0 60 #x483878 #x885888 #xE08870 #xF8C080) (oval #xF8E8A8 124 44 11)
  (oval #x584070 30 74 60 26) (oval #x584070 130 78 60 24) (oval #x384048 80 96 120 34)
  (box #x302840 71 22 20 46) (box #x483878 74 28 14 12) (poly #x302840 67 22 81 6 95 22) (big-bell 81 29 9 #xF0C050 #xA06830 #xF8E8A8 #x302840)
  (cottage 14 50 26 #x584070 #x302840 #xF8C080) (cottage 44 54 22 #x584070 #x302840 #xF8C080) (cottage 104 52 26 #x584070 #x302840 #xF8C080) (cottage 136 56 22 #x584070 #x302840 #xF8C080)
  (box #x384048 0 72 160 16) (poly #x885888 72 72 90 72 110 88 50 88) (loop for x from 2 below 160 by 7 do (line #x302840 x 74 (+ x 1) 71)))
(defview river
  (blend 0 40 #x3888C8 #x70C0E8 #xD0F0F0) (oval #xFFFFFF 36 14 13 4) (oval #xFFFFFF 48 11 9 5) (oval #xFFFFFF 126 20 15 4)
  (poly #x7898B0 0 42 26 18 52 42) (poly #x7898B0 38 42 70 14 104 42) (poly #x7898B0 92 42 122 24 160 42) (poly #xFFFFFF 63 20 70 14 77 20 70 23) (poly #xFFFFFF 21 22 26 18 31 22)
  (box #x3888C8 0 42 160 46) (loop for i below 26 do (box #x70C0E8 (chance 160) (+ 44 (chance 30)) (+ 5 (chance 8)) 1))
  (poly #x80B050 0 88 0 66 40 70 70 88) (poly #x509848 0 88 0 72 30 76 52 88)
  (box #x604028 92 62 68 4) (box #xA07040 92 60 68 3) (loop for x from 96 below 160 by 12 do (box #x604028 x 66 3 14))
  (poly #x604028 56 58 92 58 86 68 62 68) (poly #xA07040 58 60 90 60 85 66 63 66) (box #x604028 73 32 2 26) (poly #xF8F0D8 75 33 88 53 75 53) (poly #xD07040 72 36 62 53 72 53))
(defview wood
  (blend 0 88 #x1C4830 #x3C7840 #x78A858) (glow #xD0E890 88 30 40 10)
  (loop for x in '(6 34 62 112 140) for w in '(9 6 5 6 10) do (box #x284038 x 0 w 72) (poly #x284038 (- x 4) 74 (+ x (floor w 2)) 60 (+ x w 4) 74))
  (loop for x from 0 to 160 by 20 do (oval #x1C4830 x (- (chance 8) 2) 17 14)) (loop for x from 8 to 160 by 24 do (oval #x3C7840 x (- (chance 6) 4) 11 8))
  (box #x3C7840 0 72 160 16) (loop for x from 0 below 160 by 4 do (line #x1C4830 x 74 (+ x (chance 3)) (- 71 (chance 4)))) (poly #xB89868 78 72 96 72 124 88 56 88)
  (oval #x141C20 20 78 11 5) (line #x141C20 80 60 80 70 2) (oval #x141C20 88 57 9 5) (line #x141C20 94 60 94 70 2) (poly #x141C20 94 56 99 46 104 48 98 58) (path #x141C20 1 100 46 97 38 94 40) (path #x141C20 1 101 46 105 38 108 39))
(defview foundry
  (box #x382838 0 0 160 88) (loop for y from 4 below 60 by 8 for o in '(0 8 0 8 0 8 0) do (box #x281C28 0 y 160 1) (loop for x from o below 160 by 16 do (box #x281C28 x y 1 8)))
  (glow #x884030 80 56 62 10) (box #x181020 52 10 56 50) (oval #x181020 80 14 28 10) (oval #xF07020 80 46 22 13) (oval #xF8D048 80 49 16 9) (oval #xFFFFFF 80 52 9 4) (box #x181020 52 54 56 6)
  (loop for x in '(12 128) do (box #x584858 x 0 4 26) (box #x584858 (+ x 16) 0 4 26)) (big-bell 24 26 24 #xA06830 #x584858 #xF0C050) (big-bell 140 26 24 #xA06830 #x584858 #xF0C050)
  (box #x584858 0 64 160 24) (box #x281C28 0 64 160 2) (loop for x from 10 below 160 by 24 do (line #x281C28 x 66 (- x 8) 88)) (poly #xF07020 74 60 86 60 92 88 68 88) (poly #xF8D048 77 60 83 60 86 88 74 88))
(defview abbey
  (blend 0 70 #x182028 #x304050 #x587080) (oval #xC0D0D0 32 18 8)
  (box #x182028 54 26 62 44) (poly #x182028 50 28 84 4 118 28) (loop for x in '(62 78 94) do (box #x587080 x 38 11 32) (oval #x587080 (+ x 5) 38 5.5 6)) (oval #x587080 84.5 20 5)
  (box #x182028 20 40 6 30) (box #x182028 134 34 7 36) (poly #x182028 132 34 141 34 137 20) (box #x182028 146 48 5 22)
  (box #x304050 0 68 160 20) (loop for i below 24 do (box #x587080 (chance 160) (+ 70 (chance 18)) (+ 6 (chance 10)) 1))
  (loop for y from 54 below 88 do (dotimes (x 160) (when (dithered-p x y (+ 1 (* 5 (+ 1 (sin (+ (/ x 13.0) (/ y 5.0))))))) (ink-dot x y (if (< y 72) #x90A8B0 #xC0D0D0))))))
(defview hall
  (box #x302848 0 0 160 88) (loop for x in '(4 32 116 144) do (box #x483C60 x 0 12 70) (box #x6C5C88 (+ x 2) 0 3 70)) (box #x181020 18 12 12 40) (box #x181020 130 12 12 40) (box #x90A8D0 20 14 8 36) (box #x90A8D0 132 14 8 36)
  (big-bell 80 8 50 #xC89040 #x805028 #xF8E090) (line #x181020 64 0 78 8 2) (line #x181020 96 0 82 8 2)
  (box #x6C5C88 0 70 160 18) (box #x181020 0 70 160 1) (loop for y in '(75 81) do (box #x483C60 0 y 160 1)) (poly #xB83850 62 70 98 70 112 88 48 88))
(defview dawn
  (blend 0 56 #x4870B0 #x90B8E0 #xF8D8B0 #xF8F0D0) (oval #xF8F0D0 80 46 13) (loop for (x y w) in '((20 12 14) (34 9 10) (120 16 16) (134 12 9)) do (oval #xFFFFFF x y w 4))
  (oval #x7098A0 24 72 50 22) (oval #x7098A0 130 74 60 24) (box #x90B8E0 0 56 160 10)
  (oval #x80B050 40 98 90 34) (oval #x509848 130 102 90 34)
  (box #x604860 112 34 16 42) (box #xF8D8B0 115 40 10 9) (poly #xC86048 109 34 120 22 131 34) (big-bell 120 40 7 #xF0C050 #xA06830 #xFFFFFF #x604860)
  (cottage 20 62 20 #xF8F0D0 #xC86048 #x604860) (cottage 50 66 20 #xF8F0D0 #xC86048 #x604860) (loop for x from 0 below 160 by 9 do (ink-dot x (+ 78 (chance 9)) #xF8F0D0) (ink-dot (+ x 4) (+ 78 (chance 9)) #xC86048)))
(defview strand
  (blend 0 40 #x48A8C8 #x98E0E0 #xF0F0D0) (oval #xFFFFFF 40 12 14 4) (oval #xFFFFFF 118 18 16 4) (oval #xFFFFFF 108 15 8 5)
  (box #x3090B0 0 40 160 20) (loop for i below 18 do (box #x98E0E0 (chance 160) (+ 42 (chance 16)) (+ 5 (chance 8)) 1))
  (poly #x686060 120 42 128 20 134 26 142 12 150 28 156 42) (poly #xA09080 124 42 129 24 132 42) (poly #xA09080 138 42 142 18 146 42)
  (oval #xD8C088 60 78 110 22) (oval #xF0E0B0 60 80 108 21) (box #xF0E0B0 0 76 160 12) (poly #xF0E0B0 100 60 160 60 160 88 100 88)
  (poly #x483028 28 70 74 66 84 54 90 56 82 76 36 80) (poly #x785038 32 71 76 68 84 57 82 73 38 77) (line #x483028 52 68 44 36 2) (line #x483028 44 44 60 48 1) (loop for x from 40 below 78 by 9 do (line #x483028 x 70 (+ x 2) 76))
  (poly #x483028 108 78 114 62 124 62 130 78) (box #x483028 110 59 18 4) (poly #xB83020 110 60 114 50 119 42 124 51 128 60) (poly #xF8D048 115 60 119 48 123 60))
(defview stockade
  (blend 0 50 #x683848 #xC86848 #xF0B068) (loop for x from 4 to 160 by 22 do (oval #x783820 x (+ 38 (chance 6)) 15 13) (oval #xC87830 (- x 3) (+ 34 (chance 5)) 8 6))
  (loop for x from 0 below 160 by 8 do (box #x382018 x 36 8 36) (box #x987858 (+ x 1) 34 5 38) (box #xC8B090 (+ x 1) 34 1 38)) (box #x583828 0 46 160 3) (box #x583828 0 60 160 3)
  (box #x382018 62 26 36 46) (box #x281818 68 38 24 34) (poly #xA84038 58 28 80 12 102 28) (box #x583828 79 38 2 34)
  (box #xA88848 0 72 160 16) (loop for x from 3 below 160 by 9 do (line #x583828 x 76 (+ x 2) 74)) (poly #xD8C090 70 72 90 72 106 88 54 88) (box #x382018 14 6 3 30) (poly #xA84038 17 7 34 12 17 18))
(defview pass
  (blend 0 60 #x305078 #x7098C0 #xC8D8E8) (poly #x687898 0 70 34 14 66 70) (poly #xFFFFFF 24 32 34 14 45 33 38 29 34 36 30 29) (poly #x8898B0 40 70 88 2 134 70) (poly #xFFFFFF 74 22 88 2 102 23 95 19 89 28 82 20) (poly #x687898 104 70 142 20 176 70) (poly #xFFFFFF 132 33 142 20 152 34 143 30)
  (box #xE8F0F8 0 66 160 22) (loop for (x y w) in '((20 70 40) (120 72 50) (70 84 60)) do (oval #xB8CCE0 x y w 3) (oval #xFFFFFF x (- y 1) w 2))
  (loop for (x y) in '((12 50) (28 58) (136 54) (150 48)) do (box #x182038 (+ x 1) (+ y 14) 3 8) (loop for k below 3 do (poly #x284850 (+ x 2) (- (+ y (* k 5)) 6) (- x 5 k) (+ y 6 (* k 5)) (+ x 9 k) (+ y 6 (* k 5)))))
  (loop for i below 9 do (box #x9098A8 (- 84 (* i 3)) (+ 44 (* i 5)) (+ 8 (* i 5)) 3)) (loop for i below 40 do (ink-dot (chance 160) (chance 80) #xFFFFFF)))
(defview sarn
  (blend 0 70 #x302840 #x584868 #x907898) (oval #xE0D8E8 128 16 9)
  (loop for (x y w) in '((8 40 24) (38 32 22) (112 34 24) (138 44 22)) do (box #x282038 x y w 40) (poly #x282038 (- x 4) y (+ x (floor w 2)) (- y 16) (+ x w 4) y) (box #x584868 (+ x 5) (+ y 8) 4 6) (box #x584868 (+ x w -9) (+ y 8) 4 6))
  (box #x181428 68 14 26 60) (poly #x181428 64 16 81 0 98 16) (oval #x907898 81 26 7 7) (box #x907898 74 26 15 8) (oval #x282038 81 60 7 9) (box #x282038 74 60 15 14)
  (box #x584868 0 72 160 16) (loop for y from 48 below 88 do (dotimes (x 160) (when (dithered-p x y (+ 1 (* 0.16 (- y 46)) (* 3.5 (+ 1 (sin (+ (/ x 15.0) (/ y 6.0))))))) (ink-dot x y (if (< y 66) #xA898B0 #xE0D8E8))))))
(defview harrow
  (blend 0 48 #x4890C8 #x98D0E8 #xF0ECC8) (oval #xFFFFFF 30 14 17 4) (oval #xFFFFFF 40 10 9 5) (oval #xFFFFFF 116 22 20 4)
  (oval #x88A040 30 60 60 16) (oval #x486028 128 60 54 14) (box #xF0D060 0 54 160 34) (loop for y from 56 below 88 by 5 do (loop for x from (mod y 3) below 160 by 3 do (line #xB88030 x y x (+ y 2))))
  (poly #xE0C890 74 54 84 54 118 88 46 88) (loop for (x h) in '((14 20) (28 24) (42 21) (112 22) (128 25) (144 20)) do (line #x302018 x 54 x (- 54 h)) (poly #xA02030 (+ x 1) (- 54 h) (+ x 11) (- 57 h) (+ x 1) (- 61 h -14)))
  (loop for x from 4 below 60 by 8 do (oval #x302018 x 54 3 4)) (loop for x from 100 below 160 by 8 do (oval #x302018 x 54 3 4)))
(defview walls
  (blend 0 40 #x080C20 #x182858 #x304880) (setq *seed* 5) (stars #xF8F8D0 40 34) (oval #xF8F0C8 28 16 8) (oval #x182858 31 14 7)
  (box #x303858 0 34 160 40) (loop for x from 0 below 160 by 12 do (box #x303858 x 28 7 8)) (loop for y from 40 below 74 by 8 for o in '(0 8 0 8 0) do (box #x606888 0 y 160 1) (loop for x from o below 160 by 16 do (box #x606888 x y 1 8)))
  (loop for x in '(48 96) do (box #x182040 x 10 18 64) (loop for a in '(0 7 14) do (box #x182040 (+ x a) 6 4 6)) (box #xF8D860 (+ x 7) 22 4 7) (box #xF8D860 (+ x 7) 42 4 7))
  (oval #x080C20 81 50 13 13) (box #x080C20 68 50 27 24) (loop for x from 70 below 95 by 5 do (line #x606888 x 42 x 73)) (line #x606888 69 56 94 56) (line #x606888 69 66 94 66)
  (box #x182858 0 74 160 14) (loop for i below 14 do (box #x304880 (chance 160) (+ 76 (chance 11)) (+ 5 (chance 9)) 1)) (poly #x8890A8 72 74 90 74 96 88 66 88))
(defview undercroft
  (box #x101C1C 0 0 160 88) (loop for x in '(0 54 108) do (oval #x405450 (+ x 26) 34 27 28) (box #x405450 x 34 53 38) (oval #x081010 (+ x 26) 36 21 24) (box #x081010 (+ x 5) 36 43 36) (oval #x688078 (+ x 26) 34 27 28) (oval #x405450 (+ x 26) 35 25 26) (box #x405450 (+ x 1) 34 51 38) (oval #x081010 (+ x 26) 37 20 23) (box #x081010 (+ x 6) 36 41 36))
  (big-bell 80 34 22 #xC8A850 #x786028 #xF8E8A0) (line #x688078 80 12 80 32) (glow #x688078 80 46 24 8 '(#x081010))
  (big-bell 26 40 14 #x688078 #x405450 #xB0C8B8) (line #x688078 26 14 26 38) (big-bell 134 40 14 #x688078 #x405450 #xB0C8B8) (line #x688078 134 14 134 38)
  (box #x306070 0 70 160 18) (loop for i below 20 do (box #x90B8B8 (chance 160) (+ 72 (chance 15)) (+ 4 (chance 8)) 1)) (box #xC8A850 72 74 18 1) (box #xC8A850 76 78 10 1))
(defview camp
  (blend 0 60 #x0C1430 #x203058 #x405080) (setq *seed* 23) (stars #xF8F8D0 46 44) (oval #xF8F0C8 134 14 7)
  (loop for x from 2 to 164 by 15 do (let ((h (+ 24 (chance 12)))) (poly #x101C30 (- x 9) 66 x (- 62 h) (+ x 9) 66)))
  (box #x283828 0 62 160 26) (glow #x806030 80 74 44 10 '(#x283828))
  (poly #x483048 16 72 34 44 56 72) (poly #x786078 16 72 34 44 32 72) (poly #x181828 32 72 34 56 38 72) (poly #x483048 106 70 124 46 144 70) (poly #x786078 106 70 124 46 120 70) (poly #x181828 121 70 124 57 128 70)
  (line #x503020 68 80 92 74 2) (line #x503020 68 74 92 80 2) (poly #xE06020 70 77 74 64 78 68 82 54 86 67 90 63 91 77) (poly #xF8C840 75 77 79 68 82 62 86 77) (oval #xFFFFFF 81 75 3 2)
  (big-bell 58 66 13 #x90A860 #x506838 #xD0E8A0))
(defview map
  (box #xE8D0A0 0 0 160 88) (setq *seed* 3) (loop for i below 60 do (box #xD0B078 (chance 160) (chance 88) (+ 2 (chance 4)) 1))
  (poly #x6898A8 0 50 14 58 20 70 34 80 38 88 0 88) (path #x483828 1 0 50 14 58 20 70 34 80 38 88) (loop for (x y) in '((3 64) (9 72) (4 80) (18 82)) do (line #xE8D0A0 x y (+ x 4) y) (line #xE8D0A0 (+ x 2) (+ y 1) (+ x 5) (+ y 1)))
  (path #x6898A8 2 60 0 56 14 44 26 38 42 30 56 22 70) (path #x6898A8 2 160 50 148 54 132 52 120 56 116 66 100 88)
  (loop for (x y) in '((48 52) (56 46) (64 52) (52 60) (60 62) (68 60) (44 66) (72 48)) do (oval #x486838 x y 4.4 4) (oval #x88A050 (- x 1) (- y 1) 2.6 2.2) (line #x483828 x (+ y 4) x (+ y 6)))
  (loop for (x y) in '((104 20) (114 12) (126 18) (136 10) (146 20) (98 10)) do (poly #x483828 (- x 9) (+ y 8) x (- y 7) (+ x 9) (+ y 8)) (poly #xB89868 (- x 7) (+ y 7) x (- y 5) (+ x 7) (+ y 7)) (poly #xF8F0D8 (- x 3) (- y 1) x (- y 5) (+ x 3) (- y 1)))
  ;; the places: villages, the stockade, the foundry, the abbey, the capital
  (loop for (x y) in '((22 18) (34 42) (108 46)) do (box #x483828 (- x 5) (- y 3) 10 8) (box #xF8F0D8 (- x 4) (- y 2) 8 6) (poly #xB85038 (- x 7) (- y 2) x (- y 9) (+ x 7) (- y 2)) (box #x483828 (- x 1) (+ y 1) 2 3))
  (rim #x483828 70 32 12 9) (rim #x483828 69 31 14 11) (box #x483828 74 40 4 2)
  (box #x483828 85 18 14 10) (box #xB89868 86 19 12 8) (box #x483828 87 9 4 10) (box #xB85038 92 22 4 5)
  (box #x483828 133 30 12 10) (poly #x483828 131 31 139 22 147 31) (box #xF8F0D8 137 33 4 7) (oval #x6898A8 139 45 12 4)
  (loop for (x y) in '((122 60) (132 60) (127 66) (137 67)) do (box #xD0A030 x y 8 3) (loop for i below 8 by 2 do (ink-dot (+ x i) (- y 1) #xD0A030)))
  (box #x483828 82 66 26 16) (box #xF8F0D8 83 69 24 12) (loop for x in '(82 92 104) do (box #x483828 x 60 5 20) (box #xB85038 (+ x 1) 62 3 4)) (poly #x483828 90 62 94 52 99 62) (box #x483828 92 74 6 7)
  (rim #x483828 0 0 160 88) (rim #xB89868 1 1 158 86))
(defparameter *letters*                         ; for the title
  '((#\B "####." "##.##" "##.##" "####." "##.##" "##.##" "##.##" "####.") (#\E "#####" "##..." "##..." "####." "##..." "##..." "##..." "#####") (#\L "##..." "##..." "##..." "##..." "##..." "##..." "##..." "#####")
    (#\W "##..##" "##..##" "##..##" "##..##" "##..##" "######" "######" ".#..#.") (#\A ".###." "##.##" "##.##" "##.##" "#####" "##.##" "##.##" "##.##") (#\R "####." "##.##" "##.##" "####." "###.." "##.##" "##.##" "##.##")
    (#\D "####." "##.##" "##.##" "##.##" "##.##" "##.##" "##.##" "####.") (#\N "##..##" "###.##" "######" "######" "##.###" "##..##" "##..##" "##..##")))
(defun big-word (text y)
  (let ((x (floor (- 160 (loop for ch across text sum (* 2 (1+ (length (cadr (assoc ch *letters*))))))) 2)))
    (loop for ch across text
          do (let ((rows (cdr (assoc ch *letters*))))
               (loop for pass from 0 to 1
                     do (loop for row in rows for j from 0
                              do (loop for c across row for i from 0
                                       do (when (char= c #\#) (if (= pass 0) (box #x181020 (+ x (* 2 i) -1) (+ y (* 3 j) -1) 4 5) (box (if (< j 3) #xFFF4D0 (if (< j 6) #xF8D060 #xD89038)) (+ x (* 2 i)) (+ y (* 3 j)) 2 3))))))
               (incf x (* 2 (1+ (length (car rows)))))))))
(defview title
  (blend 0 88 #x101830 #x203058 #x405890) (setq *seed* 9) (stars #xFFF4D0 50 60) (glow #x405890 80 38 46 12)
  (big-bell 80 6 54 #x587098 #x304068 #x90B0D0)
  (poly #x101830 0 88 0 74 24 66 46 76 70 70 100 78 126 68 160 76 160 88)
  (big-word "BELLWARDEN" 30))
(defconst +views+ (length *views*))
(defun view-number (name) (or (position name *views* :key #'car :test #'same) (error "There is no view of ~S" name)))
(defparameter *view-tables*
  (loop for (nil . canvas) in *views*
        collect (progn (setq *canvas* canvas *wide* 160 *high* 88)
                       (let ((palettes (some-palettes (picture-heaps 160 88) 4))) (cons palettes (cut canvas 160 88 palettes))))))
(defdata view-tiles-0 u8 (flat (mapcar #'second (subseq *view-tables* 0 4)))) ; 3520 bytes each, and a table has at most 16 KB
(defdata view-tiles-1 u8 (flat (mapcar #'second (subseq *view-tables* 4 8))))
(defdata view-tiles-2 u8 (flat (mapcar #'second (subseq *view-tables* 8 12))))
(defdata view-tiles-3 u8 (flat (mapcar #'second (subseq *view-tables* 12 16))))
(defdata view-tiles-4 u8 (flat (mapcar #'second (subseq *view-tables* 16))))
(defdata view-cells (array u8 +views+ 220) (flat (mapcar (lambda (v) (mapcar (lambda (n) (+ n 9)) (third v))) *view-tables*)))
(defdata view-colors (array u8 +views+ 32) (flat (mapcar (lambda (v) (palette-bytes (first v))) *view-tables*)))

(defun quantized (table wide high)
  "The picture as the console shows it, for a look at it."
  (destructuring-bind (palettes nil which) table
    (loop for n in which for k from 0
          do (let ((x (* 8 (mod k (floor wide 8)))) (y (* 8 (floor k (floor wide 8)))))
               (dotimes (j 8) (dotimes (i 8) (ink-dot (+ x i) (+ y j) (closest (at (+ x i) (+ y j)) (nth n palettes))))))))
  *canvas*)
