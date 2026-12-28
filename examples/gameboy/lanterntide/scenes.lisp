;;;; scenes.lisp -- the places on Gullhithe and off it, 160 by 80 pixels each.  Who is there stands with their feet at row 74.

(in-package :gb-user)

(defparameter *scenes* nil)                     ; (name . canvas)
(defmacro defscene (name &rest body)
  `(progn (new-canvas 160 80 0) (setq *seed* 1) ,@body (setq *scenes* (append *scenes* (list (cons ',name *canvas*))))))

(defparameter *lights* '(#x60E078 #x58B0FF #xF89850 #xC080FF) "Green for the hedge, blue for the tide, copper for mending, violet for shape.")

(defun lantern (x y c &optional (dark #x201830))
  "A small one, its middle at X, Y."
  (box dark (- x 1) (- y 4) 3 1) (box dark (- x 2) (- y 3) 5 6) (box c (- x 1) (- y 2) 3 4) (dot x y #xFFFFE8) (dot x (- y 1) #xFFFFE8))
(defun moon (x y r) (oval #xF8F0C8 x y r) (oval #xE0D0A0 (- x (* r 0.3)) (+ y (* r 0.2)) (* r 0.25)) (oval #xE0D0A0 (+ x (* r 0.4)) (- y (* r 0.3)) (* r 0.17)))
(defun night (y1) (blend 0 y1 #x101038 #x202868 #x404890 #x7060A0))
(defun house (x y w wall roof &optional (lit #xF8C850))
  "A house from Y down to row 66 with a pointed roof and windows."
  (box wall x y w (- 66 y)) (poly roof (- x 2) y (+ x (floor w 2)) (- y (floor w 2)) (+ x w 2) y)
  (loop for wy from (+ y 4) below 56 by 12
        do (loop for wx from (+ x 4) to (- (+ x w) 8) by 9 for n from (+ x wy) do (box (if (= (mod n 5) 1) #x282050 lit) wx wy 5 6) (box wall (+ wx 2) wy 1 6))))

(defscene seawall                               ; the harbour at night, and no sea
  (night 52) (stars #xF8F0C8 40 40) (moon 128 14 9)
  (blend 50 80 #x7060A0 #x685878 #x484060)
  (loop for (x y w) in '((60 56 30) (100 60 40) (84 66 24) (120 70 30)) do (box #x907898 x y w 1))
  (poly #x302848 0 34 70 40 64 52 0 60)
  (box #x504868 0 56 160 6) (box #x383050 0 62 160 18) (box #x7868A0 0 56 160 1)
  (loop for y in '(64 70 76) for o in '(0 8 0) do (box #x282040 0 y 160 1) (loop for x from o below 160 by 16 do (box #x282040 x y 1 6)))
  (loop for x from 12 below 160 by 17 for n from 0 do (box #x201830 x 44 1 12) (lantern x 43 (nth (mod n 4) *lights*)) (box #x201830 (- x 1) 38 3 1)))

(defscene workshop
  (box #x704830 0 0 160 64) (loop for x from 0 below 160 by 16 do (box #x583420 x 0 1 64))
  (box #x402418 0 6 160 4) (box #x402418 0 62 160 3) (box #x8A6040 0 65 160 15) (loop for y in '(69 74) do (box #x583420 0 y 160 1))
  (box #x402418 104 14 42 38) (box #x202868 107 17 36 32) (oval #xF8F0C8 134 25 5) (dot 114 22 #xF8F0C8) (dot 122 36 #xF8F0C8) (dot 138 42 #xF8F0C8) (box #x402418 124 17 2 32) (box #x402418 107 32 36 2) (box #x8A6040 100 52 50 3)
  (loop for x from 10 to 90 by 10 for h in '(14 18 12 16 20 13 17 15 19) do (box #xF8ECD0 x 10 1 4) (box (if (evenp (floor x 10)) #xF8E0A0 #xE8B868) (- x 1) 14 3 h) (box #xF8ECD0 (- x 1) 14 1 (- h 2)))
  (box #x402418 6 46 80 3) (loop for x from 10 to 80 by 9 for c in '(#xF8ECD0 #xE8B868 #xF8ECD0 #xE8B868 #xF8E0A0 #xF8ECD0 #xE8B868 #xF8ECD0) for h in '(7 5 9 6 8 5 9 6) do (box c x (- 46 h) 4 h) (box #x402418 (+ x 1) (- 45 h) 1 1))
  (glow #xE8B868 78 34 20 7 '(#x704830)) (oval #xF8E0A0 78 33 1.6 3) (box #xF8F8F0 78 33 1 2))

(defscene square
  (night 66) (stars #xF8F0C8 30 30) (moon 22 13 7)
  (house 2 38 26 #x403868 #x282050) (house 30 32 28 #x584878 #x382858) (house 104 34 26 #x584878 #x382858) (house 132 40 28 #x403868 #x282050)
  (box #x685888 68 14 24 52) (poly #x382858 64 14 80 0 96 14) (box #x483868 68 14 3 52) (oval #xF8F0C8 80 25 8) (oval #x201830 80 25 8.6) (oval #xF8F0C8 80 25 7.4) (path #x201830 1 80 20 80 25 84 27)
  (box #x282050 75 48 10 18) (oval #x282050 79.5 48 5) (box #xF8C850 77 52 6 14)
  (box #x504878 0 66 160 14) (loop for y in '(68 72 76) for o in '(0 5 2) do (loop for x from o below 160 by 10 do (box #x685888 x y 6 2)))
  (loop for x in '(16 61 99 144) for c in *lights* do (box #x201830 x 46 1 22) (glow c x 42 7 5) (lantern x 42 c)))

(defscene garden
  (blend 0 60 #x102038 #x183848 #x285850) (stars #xD0F0C0 18 26)
  (oval #x183020 118 60 38 40) (oval #x20402C 118 62 34 38) (oval #x305838 110 52 22 22)
  (oval #xF8D068 106 44 7) (box #x183020 105 37 2 14) (box #x183020 99 43 14 2) (oval #x583828 134 58 8 11) (box #x583828 126 58 17 12) (dot 131 60 #xF8D068)
  (box #x504038 124 12 7 14) (oval #x7890A0 128 8 4 2) (oval #x7890A0 134 4 5 2)
  (box #x20402C 0 58 160 22) (box #x305838 0 64 160 16) (loop for x from 0 below 160 by 3 do (line #x68A048 x (- 66 (chance 4)) (+ x (chance 3)) 68))
  (loop for (x y r h) in '((18 40 14 26) (44 52 9 14) (2 54 8 12)) do (box #xD8D0B0 (- x 2) y 5 h) (oval #xB83848 x y r (* r 0.6)) (box #xD8D0B0 (- x r) (+ y 1) (+ 1 (* 2 r)) 2) (box #x305838 (- x r) (+ y 3) (- r 2) 6) (box #x305838 (+ x 3) (+ y 3) (- r 2) 6)
    (oval #xF8E8D0 (- x (floor r 2)) (- y 3) 1.6) (oval #xF8E8D0 (+ x (floor r 3)) (- y 4) 1.6))
  (box #x183848 0 45 4 20)
  (oval #x285878 80 76 30 4) (box #x7890A0 70 75 12 1) (box #x7890A0 86 77 8 1))

(defscene meadow
  (blend 0 80 #x101038 #x202868 #x384888) (stars #xF8F0C8 45 50) (glow #x384888 118 38 40 12) (moon 118 38 26)
  (oval #x204838 60 124 110 66) (oval #x183028 150 110 60 46) (oval #x285840 40 134 110 70)
  (loop for x from 0 below 160 by 4 do (line #x58A060 x (- 73 (chance 5)) (+ x 1) 75)) (box #x204838 0 75 160 5)
  (loop for (x y) in '((12 70) (30 68) (70 71) (140 72) (120 70)) do (dot x y #xF8F0C8) (dot (+ x 1) (- y 1) #xF8F0C8) (dot (+ x 2) y #xF8F0C8))
  (loop for (x y) in '((104 63) (118 65) (132 65)) do (oval #x101038 x y 4 3) (oval #x101038 (+ x 3) (- y 4) 2) (line #x101038 (+ x 3) (- y 9) (+ x 3) (- y 5)) (line #x101038 (+ x 5) (- y 9) (+ x 4) (- y 5))))

(defscene boat                                  ; the Maybe, on her side in the mud
  (night 54) (stars #xF8F0C8 36 44)
  (blend 52 80 #x685878 #x584858 #x403848) (loop for (x y w) in '((4 58 30) (20 64 24) (110 60 40) (90 70 40) (10 74 36)) do (box #x907898 x y w 1))
  (poly #x382020 28 38 152 22 140 62 60 68) (poly #x905838 30 40 150 25 138 60 62 65) (line #xD89050 29 39 152 23 2) (line #x603828 36 47 146 34) (line #x603828 46 55 142 45)
  (line #x603828 92 30 74 0 3) (poly #xC8C0D0 80 4 124 18 96 28) (poly #x9890B0 100 14 124 18 96 28) (line #x382020 78 2 126 19)
  (oval #xF8C850 118 42 3.4) (oval #xF8C850 104 45 3.4) (oval #xF8C850 132 39 3.4)
  (box #x584858 0 72 160 8) (box #x907898 0 72 160 1) (glow #x58B0FF 36 30 9 6) (lantern 36 32 #x58B0FF))

(defscene sky
  (blend 0 80 #x101038 #x202868 #x4858A0 #x8088C8 #x8088C8) (stars #xF8F0C8 50 44) (moon 124 20 13)
  (loop for (x y r) in '((6 66 16) (34 72 14) (62 68 13) (92 74 15) (120 66 14) (150 70 17)) do (oval #xA8B0E0 x y r (* r 0.7)))
  (loop for (x y r) in '((4 74 18) (30 78 14) (60 76 16) (94 80 16) (126 75 15) (156 78 16)) do (oval #xE8ECFF x y r (* r 0.7)))
  (box #xE8ECFF 0 76 160 4) (oval #x8088C8 40 30 12 3) (oval #x8088C8 48 27 7 3) (oval #x8088C8 146 44 14 3))

(defun cog (c x y r teeth hole)
  (dotimes (k teeth) (let* ((a (/ (* 6.2832 k) teeth)) (dx (cos a)) (dy (sin a))) (line c (round (+ x -1 (* r 0.7 dx))) (round (+ y -1 (* r 0.7 dy))) (round (+ x -1 (* (+ r 2) dx))) (round (+ y -1 (* (+ r 2) dy))) 3)))
  (oval c x y r) (oval hole x y (* r 0.62)) (line c (- x r -2) y (+ x r -2) y 2) (line c x (- y r -2) x (+ y r -2) 2) (oval c x y (* r 0.25)))

(defscene shop
  (box #x384858 0 0 160 66) (loop for y from 7 below 66 by 8 do (box #x2C3848 0 y 160 1))
  (loop for y in '(20 42) do (box #x603828 4 y 74 3) (box #x382020 4 (+ y 3) 74 1))
  (cog #xD89050 14 12 6 8 #x384858) (box #x90A8B8 28 10 9 10) (box #xC8D8E0 28 10 2 10) (box #xD89050 27 8 11 2) (cog #x90A8B8 50 12 6 8 #x384858) (oval #xB85838 68 14 6 6) (box #xB85838 66 5 5 4)
  (box #xB85838 8 32 10 10) (box #xF8C850 10 34 6 5) (oval #x90A8B8 30 36 6 6) (oval #xC8D8E0 28 34 2) (box #xD89050 42 30 6 12) (box #xB85838 52 34 12 8) (box #xF8C850 57 36 2 3) (path #xC8D8E0 1 70 41 74 30)
  (box #x382020 98 10 48 34) (box #x202868 101 13 42 28) (oval #xF8F0C8 130 21 4) (box #x382020 121 13 2 28) (cog #xD89050 112 28 7 8 #x202868)
  (box #x603828 0 60 160 6) (box #x905838 0 60 160 1) (box #x483840 0 66 160 14) (loop for x from 6 below 160 by 20 do (box #x382020 x 66 1 14))
  (line #x382020 88 0 88 12) (glow #xF8C850 88 18 14 7 '(#x384858)) (lantern 88 17 #xF89850))

(defscene clock
  (blend 0 80 #x302030 #x402838 #x583438) (loop for y from 0 below 70 by 10 do (loop for x from (* 7 (mod y 4)) below 160 by 26 do (box #x483040 x y 12 1)))
  (cog #x805030 30 22 24 16 #x402838) (cog #xD89050 78 30 17 12 #x402838) (cog #x805030 128 34 28 18 #x402838) (cog #xF8C850 104 8 9 8 #x302030) (cog #xD89050 52 58 12 10 #x483040)
  (line #xF8E8A0 80 34 80 60) (oval #xF8E8A0 80 60 5) (oval #xD89050 80 60 3)
  (box #x603828 0 72 160 8) (box #x905838 0 72 160 1) (loop for x from 10 below 160 by 24 do (box #x382020 x 73 1 7)))

(defscene tower
  (box #x483870 0 0 160 66) (loop for y from 0 below 66 by 9 for o from 0 do (box #x382858 0 y 160 1) (loop for x from (if (evenp o) 0 10) below 160 by 20 do (box #x382858 x y 1 9)))
  (oval #x282050 80 22 17 18) (box #x282050 63 22 35 26) (oval #x202868 80 22 14 15) (box #x202868 66 22 29 23) (stars #xF8F0C8 40 44 '(#x202868)) (box #x282050 79 8 2 38) (box #x685888 60 47 41 3)
  (flet ((mask (x y c) (oval c x y 7 8) (oval #x201830 (- x 3) (- y 1) 2 1.5) (oval #x201830 (+ x 3) (- y 1) 2 1.5) (box #x201830 (- x 1) (+ y 3) 3 1)))
    (mask 14 20 #xB08050) (poly #xB08050 7 16 7 9 13 13) (poly #xB08050 21 16 21 9 15 13) (poly #xF8C850 12 20 16 20 14 25)
    (mask 42 24 #xE8E0D0) (path #xE8E0D0 1 41 17 38 11 35 10) (path #xE8E0D0 1 43 17 46 11 49 10)
    (mask 118 24 #x685888) (poly #x685888 111 21 111 11 118 17) (poly #x685888 125 21 125 11 118 17) (box #xF8C850 114 22 3 2) (box #xF8C850 120 22 3 2)
    (mask 146 20 #xE8E0D0))
  (box #x605078 0 66 160 14) (box #x8878A0 0 66 160 1) (box #x483870 0 71 160 1) (box #x483870 0 76 160 1)
  (glow #xC080FF 80 40 14 6 '(#x202868)) (lantern 80 42 #xC080FF))

(defscene roofs
  (night 76) (stars #xF8F0C8 40 40) (moon 34 16 11)
  (box #x7060A0 0 54 160 1) (loop for x from 4 below 160 by 9 for n from 0 do (dot x 53 (nth (mod n 4) *lights*)) (dot x 52 (nth (mod n 4) *lights*)))
  (poly #x282050 -10 80 20 44 56 80) (poly #x282050 100 80 134 40 176 80) (poly #x382858 40 80 78 52 116 80)
  (box #x584878 124 28 12 22) (box #x382858 122 26 16 3) (oval #x8078A8 134 18 5 3) (oval #x8078A8 141 11 6 3)
  (box #x584878 0 72 160 8) (box #x8878A0 0 72 160 1) (loop for x from 0 below 160 by 8 do (box #x382858 x 73 1 3) (box #x382858 (+ x 4) 76 1 4)) (box #x382858 0 76 160 1)
  (box #x382858 72 62 12 11) (box #xF8C850 74 64 8 9) (box #x382858 77 64 2 9))

(defscene seabed                                ; where the sea should be
  (blend 0 44 #x101038 #x202868 #x404890 #x7870A8) (stars #xF8F0C8 50 36)
  (box #x484060 100 38 60 6) (loop for x from 102 below 160 by 6 for n from 0 do (dot x 36 (nth (mod n 4) *lights*)) (dot x 37 (nth (mod n 4) *lights*)))
  (blend 44 80 #x7870A8 #x908090 #xB09880) (loop for (x y w) in '((0 50 40) (70 48 50) (30 56 36) (110 58 44) (4 66 30) (60 68 48) (130 72 30) (20 77 50)) do (box #x685878 x y w 1) (box #xC8B8A0 (+ x 3) (+ y 1) (- w 8) 1))
  (path #x382838 3 4 62 14 60 44 58) (loop for x in '(6 14 22 30 38) for h in '(24 32 36 32 22) do (path #x382838 2 x 60 (- x 4) (- 60 (floor h 2)) (+ x 2) (- 60 h)) (path #x504048 1 (+ x 2) 60 (- x 2) (- 60 (floor h 2))))
  (stamp 92 60 (list #\s #xF07850) "...s..." "...s..." "sssssss" ".sssss." "..sss.." ".ss.ss." ".s...s.") (oval #xF8ECD0 140 65 3 2) (box #x908090 138 65 5 1))

(defscene deep                                  ; where the Tide is
  (box #x081028 0 0 160 80) (glow #x103050 112 48 78 17) (glow #x186080 112 50 52 16) (glow #x30A0B0 112 54 32 13)
  (poly #x101830 0 0 26 0 14 30 22 52 0 80) (poly #x101830 160 0 144 0 152 26 146 48 160 70) (poly #x101830 40 0 58 0 50 14)
  (stars #x90E0F0 26 70 '(#x081028 #x103050))
  (box #x103050 0 72 160 8) (loop for x from 0 below 160 by 5 do (box #x186080 x (+ 72 (chance 3)) 4 1)) (box #x30A0B0 82 72 60 2) (box #x186080 0 75 160 1))

(defscene underwater
  (blend 0 80 #x68D0E0 #x3090C0 #x205890 #x183060)
  (loop for x in '(10 50 96 134) do (loop for y from 0 below 56 do (dotimes (i 9) (when (dithered-p (+ x i) y 7) (dot (- (+ x i) (floor y 3)) y #x90E8F0)))))
  (box #x183060 0 74 160 6) (oval #x183060 30 78 26 8) (oval #x183060 140 78 30 9)
  (loop for x in '(8 20 144 154 74) for h in '(44 30 48 32 20) do (loop for y from (- 78 h) below 78 do (box #x208868 (+ x (round (* 3 (sin (/ y 5.0))))) y 3 1) (when (= (mod y 7) 0) (box #x40B878 (+ x (round (* 3 (sin (/ y 5.0)))) 3) y 4 2))))
  (loop for (x y) in '((60 20) (64 12) (61 5) (120 34) (124 26)) do (oval #xD8F8F8 x y 2) (dot x y #x68D0E0))
  (flet ((fish (x y c) (oval c x y 5 3) (poly c (+ x 4) y (+ x 9) (- y 3) (+ x 9) (+ y 3)) (dot (- x 3) (- y 1) #x183060))) (fish 100 18 #xF8C850) (fish 116 13 #xF8C850) (fish 36 40 #xF8C850)))

(defscene dawn                                  ; the sea is home
  (blend 0 46 #x7058A0 #xC878A8 #xF8A888 #xF8D890) (oval #xF8F8D0 104 44 13) (glow #xF8F8D0 104 44 24 7)
  (oval #xF8D0C0 30 12 16 3) (oval #xF8D0C0 42 9 9 3) (oval #xF8D0C0 142 18 14 3)
  (blend 46 64 #xF8A888 #x6888C0 #x3060A0) (box #x6888C0 0 46 160 1)
  (loop for y from 47 below 63 by 3 do (box #xF8F8D0 (- 104 (chance 8) 4) y (+ 8 (chance 8)) 1)) (loop for (x y w) in '((10 50 20) (50 54 16) (130 52 18) (24 59 22) (70 60 14) (140 58 16)) do (box #xD0E0F0 x y w 1))
  (box #x806898 0 63 160 3) (box #x584878 0 66 160 14) (box #xF8D0C0 0 63 160 1) (loop for y in '(70 75) for o in '(0 8) do (box #x483868 0 y 160 1) (loop for x from o below 160 by 16 do (box #x483868 x y 1 5)))
  (loop for x from 8 below 160 by 18 for n from 0 do (box #x382858 x 54 1 9) (lantern x 53 (nth (mod n 4) *lights*))))

;;; ---- the title -----------------------------------------------------------------------------------------------------------------------------------

(defparameter *letters*
  '((#\L "##..." "##..." "##..." "##..." "##..." "##..." "#####") (#\A ".###." "##.##" "##.##" "#####" "##.##" "##.##" "##.##") (#\N "##..#" "###.#" "#####" "##.##" "##..#" "##..#" "##..#")
    (#\T "#####" ".##.." ".##.." ".##.." ".##.." ".##.." ".##..") (#\E "#####" "##..." "##..." "####." "##..." "##..." "#####") (#\R "####." "##.##" "##.##" "####." "##.##" "##.##" "##.##")
    (#\I "####" ".##." ".##." ".##." ".##." ".##." "####") (#\D "####." "##.##" "##.##" "##.##" "##.##" "##.##" "####.")))
(defun big-word (word x y size c shade)
  (loop for ch across word
        do (let ((rows (cdr (assoc ch *letters*))))
             (loop for (color dx dy) in (list (list shade 2 2) (list shade 1 1) (list c 0 0))
                   do (loop for row in rows for j from 0
                            do (loop for p across row for i from 0
                                     do (when (char= p #\#) (box (if (and (eql color c) (> j 3)) #xF8B848 color) (+ x dx (* size i)) (+ y dy (* size j)) size size)))))
             (incf x (* size (1+ (length (car rows))))))))
(defscene title
  (night 60) (stars #xF8F0C8 50 50)
  (box #x7060A0 0 60 160 20) (blend 60 80 #x7060A0 #x504070)
  (big-word "LANTERN" 18 6 3 #xF8F0C8 #x181028) (big-word "TIDE" 46 32 3 #xF8F0C8 #x181028)
  (box #x282040 0 72 160 8) (box #x7868A0 0 72 160 1)
  (loop for x from 8 below 160 by 16 for n from 0 do (box #x181028 x 63 1 9) (glow (nth (mod n 4) *lights*) x 62 6 5) (lantern x 62 (nth (mod n 4) *lights*) #x181028)))

(defun scene (name) (or (position name *scenes* :key #'car :test #'string=) (error "No place is called ~S" name)))

;;; ---- tables ------------------------------------------------------------------------------------------------------------------------------------------

(defparameter *scene-tables*                    ; the seven palettes, the 200 tiles, and the palette of each
  (loop for (nil . canvas) in *scenes*
        collect (progn
                  (setq *canvas* canvas *wide* 160 *high* 80)
                  (let* ((heaps (loop for y below 80 by 8 append (loop for x below 160 by 8 collect (tile-heap x y))))
                         (palettes (find-palettes heaps 7 4)) (which nil) (bytes nil))
                    (setq palettes (loop for i below 7 for p = (or (nth i palettes) (list 0)) collect (append p (make-list (- 4 (length p)) :initial-element (car p)))))
                    (loop for heap in heaps for i from 0
                          do (let ((best 0) (least nil))
                               (loop for p in palettes for n from 0 do (let ((l (loss heap p))) (when (or (null least) (< l least)) (setq best n least l))))
                               (push best which) (push (tile-bytes (* 8 (mod i 20)) (* 8 (floor i 20)) (nth best palettes)) bytes)))
                    (list palettes (apply #'append (nreverse bytes)) (nreverse which))))))
(defconst +scenes+ (length *scenes*))
(defun scene-bytes (from to) (loop for (nil bytes) in (subseq *scene-tables* from (min to (length *scene-tables*))) append bytes))
(defdata scene-art-0 u8 (scene-bytes 0 4)) (defdata scene-art-1 u8 (scene-bytes 4 8)) (defdata scene-art-2 u8 (scene-bytes 8 12)) (defdata scene-art-3 u8 (scene-bytes 12 16))
(defdata scene-cells (array u8 +scenes+ 200) (loop for (nil nil which) in *scene-tables* append (mapcar (lambda (n) (logior 8 (1+ n))) which)))
(defdata scene-colors (array u8 +scenes+ 56) (loop for (palettes) in *scene-tables* append (loop for p in palettes append (apply #'color-bytes (mapcar #'rgb-list p)))))
