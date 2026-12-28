;;;; figures.lisp -- Fen, the shapes she takes, and those she meets, 32 by 32 pixels each: sixteen sprites.
;;;;
;;;; A figure has two palettes of three colors, and each of its sprites the one that suits it better.  Both begin with the ink, with which
;;;; INKED draws a line around everything.

(in-package :gb-user)

(defparameter *figures* nil)                    ; (name (palette palette) . canvas)
(defconst +ink+ #x181028)
(defparameter *ink* #x181028)
(defun inked ()
  "A line of ink around the drawing."
  (let ((found nil))
    (dotimes (y 32) (dotimes (x 32) (when (and (null (at x y)) (or (at (1- x) y) (at (1+ x) y) (at x (1- y)) (at x (1+ y)))) (push (cons x y) found))))
    (dolist (p found) (dot (car p) (cdr p) *ink*))))
(defmacro deffigure (name colors &rest body)
  "COLORS are four: two for each palette.  BODY can call them A, B, C and D, and the ink I."
  `(let* ((colors ',colors) (a (first colors)) (b (second colors)) (c (third colors)) (d (fourth colors)) (i *ink*))
     (declare (ignorable a b c d i))
     (new-canvas 32 32) ,@body
     (setq *figures* (append *figures* (list (list* ',name (list (list nil *ink* a b) (list nil *ink* c d)) *canvas*))))))

;;; ---- Fen, and then her ten shapes, in the order of *SHAPES* ----------------------------------------------------------------------------------

(deffigure fen (#xF8D0A8 #xC85020 #x2F8088 #xF8C840)
  (poly c 9 30 11 20 20 20 23 30)               ; coat
  (box d 15 21 2 10) (box d 12 26 2 3)
  (oval b 15.5 14 7.6 6.4)                      ; hair
  (box b 8 14 3 7) (box b 21 14 3 7)
  (oval a 15.5 15 5.2 5)
  (box b 10 10 11 2) (dot 12 12 b) (dot 13 12 b) (dot 18 12 b)
  (box i 13 14 1 3) (box i 18 14 1 3) (box b 15 18 2 1)
  (oval c 15.5 6 11 1.6) (poly c 9 6 13 1 19 0 24 2 20 3 21 6) (box d 10 4 12 1)
  (path c 2 8 22 5 25) (path c 2 22 22 26 24) (box a 4 25 2 2) (box a 27 24 2 2)
  (box i 27 26 1 1) (box d 25 27 5 1) (rim i 25 28 5 3) (box a 26 28 3 2)
  (box i 12 30 3 1) (box i 18 30 3 1)
  (inked))

(deffigure hare (#xD8A878 #xA06840 #xF8ECD8 #xD8A878)
  (poly b 12 13 8 2 10 0 13 3 16 12) (poly a 17 12 17 2 20 0 22 3 20 13) (poly b 18 11 18 4 20 3 19 11)
  (oval b 13 24 9 6) (oval a 16 24 8 5.5) (oval b 10 25 5 4.5) (oval c 4 24 2.6)
  (oval a 19 15 6 5) (oval c 23 17 2.6 2) (box i 25 16 1 1) (box i 20 13 2 3) (dot 20 13 c)
  (oval c 20 24 3 4) (box a 18 28 6 2) (box b 7 29 8 2)
  (inked))

(deffigure toad (#x88A840 #x587028 #xE8E0A0 #xF0A830)
  (oval b 15.5 22 13 8) (oval a 15.5 20 12 8) (oval c 15.5 25 8 5)
  (oval a 8 11 4) (oval a 23 11 4) (oval d 8 11 2.6) (oval d 23 11 2.6) (box i 7 11 3 1) (box i 22 11 3 1)
  (path i 1 7 19 11 21 20 21 24 19)
  (dot 13 13 b) (box b 15 12 2 2) (box b 18 15 2 1) (box b 4 20 2 2) (box b 26 20 2 2)
  (box a 3 28 8 2) (box a 21 28 8 2) (dot 5 30 b) (dot 8 30 b) (dot 23 30 b) (dot 26 30 b)
  (inked))

(deffigure teapot (#xF4F0E8 #xB0B8D0 #x4870C0 #xF8C840)
  (path b 3 24 13 28 15 28 21 23 24)            ; handle
  (poly a 9 19 3 11 1 12 5 21 9 25)             ; spout
  (oval b 16 21 9.5 8.5) (oval a 15 20 9 8) (box b 11 29 10 1)
  (box c 9 12 13 1) (oval a 15.5 10 5 2) (oval d 15.5 6.5 1.6)
  (box i 12 17 1 3) (box i 18 17 1 3) (stamp 13 21 (list #\i i) "i..i" ".ii.")
  (box c 8 24 15 1) (dot 10 25 c) (dot 14 25 c) (dot 18 25 c) (dot 21 25 c)
  (stamp 0 3 (list #\b b) "..b" ".b." "b.." ".b." "..b")
  (inked))

(deffigure owl (#xB08050 #x704828 #xF8E8C8 #xF8B828)
  (poly b 6 6 9 5 13 9 18 9 22 5 25 6 25 14 6 14)
  (oval b 15.5 19 11 11) (oval a 15.5 19 8 10)
  (oval c 15.5 23 5.5 6) (loop for (x y) in '((13 21) (17 21) (15 23) (12 24) (18 24) (14 26) (17 26)) do (box a x y 2 1))
  (oval c 11 12 4.5) (oval c 20 12 4.5) (oval d 11 12 2.8) (oval d 20 12 2.8) (box i 10 11 2 3) (box i 20 11 2 3)
  (poly d 14 14 17 14 15.5 18)
  (line i 6 17 8 27) (line i 25 17 23 27) (box d 11 30 3 1) (box d 17 30 3 1)
  (inked))

(deffigure moth (#xF8ECD0 #xC8A070 #xB070E0 #xF8ECD0)
  (poly b 14 15 3 5 0 8 2 18 13 20) (poly b 17 15 28 5 31 8 29 18 18 20)
  (poly a 14 16 4 7 2 9 4 16 13 19) (poly a 17 16 27 7 29 9 27 16 18 19)
  (poly b 13 19 5 20 6 28 10 29 15 22) (poly b 18 19 26 20 25 28 21 29 16 22)
  (oval c 7 12 2.6) (oval c 24 12 2.6) (dot 7 12 i) (dot 24 12 i) (oval c 9 24 1.8) (oval c 22 24 1.8)
  (oval a 15.5 14 2.6 3) (oval b 15.5 21 2 6) (box a 14 20 4 1) (box a 14 23 4 1)
  (box i 14 13 1 2) (box i 17 13 1 2)
  (path a 1 14 11 11 6 8 5) (path a 1 17 11 20 6 23 5)
  (inked))

(deffigure otter (#xA87048 #x704028 #xF0D8B0 #xA87048)
  (path b 3 9 27 4 28 1 24) (oval b 14 22 7.5 8) (oval a 15 21 6.5 8) (oval c 16 21 4 6.5)
  (oval a 16 9 7 6) (oval b 10 5 2) (oval b 22 5 2) (oval c 17 12 4.5 3)
  (box i 13 8 2 2) (box i 19 8 2 2) (box i 16 10 3 2) (path i 1 15 14 17 13 19 14)
  (dot 9 12 c) (dot 8 13 c) (dot 24 12 c) (dot 25 13 c)
  (oval i 17 20 3 2.2) (oval c 17 20 2 1.2) (path a 2 10 17 14 20) (path a 2 22 17 20 20)
  (box b 9 29 6 2) (box b 17 29 6 2)
  (inked))

(deffigure cat (#x484060 #x282440 #xF8E058 #xF8A8B0)
  (path a 3 23 27 28 25 28 17 25 13) (oval a 15 24 8 6.5) (oval b 15 27 5 4)
  (oval a 13.5 12 7.5 6.5) (poly a 6 11 6 1 12 6) (poly a 21 11 21 1 15 6) (poly d 8 8 8 4 11 7) (poly d 19 8 19 4 16 7)
  (oval c 10 11.5 2) (oval c 17 11.5 2) (box i 10 10 1 4) (box i 17 10 1 4) (box d 13 14 2 1)
  (box a 9 29 4 2) (box a 16 29 4 2) (line c 9 18 18 18) (box c 13 19 2 2)
  (inked))

(deffigure cloud (#xF8F8FF #xB8C8E8 #x88A0D0 #xF8A8B8)
  (oval b 9 19 8 6) (oval b 22 19 8.5 6.5) (oval b 15 17 9 9)
  (oval a 9 17.5 7 5) (oval a 22 17.5 7.5 5.5) (oval a 14 14 8 7) (box a 6 17 20 4)
  (box i 12 14 2 3) (box i 19 14 2 3) (path i 1 15 18 16 19 17 19 18 18) (box d 9 18 3 1) (box d 21 18 3 1)
  (stamp 6 25 (list #\c c) "...c......c....c.." "..cc.....cc...cc.." "..................." "c......c......c...." )
  (inked))

(deffigure wyrm (#x70D0B8 #x288078 #xF0F0C0 #xF07858)
  (path b 5 6 25 12 27 19 25 21 20 16 17 12 13 14 8)
  (path a 4 6 25 12 27 18 25 20 20 15 17 11 13 14 8)
  (path a 3 6 25 2 21) (poly d 0 18 5 19 4 23)
  (oval a 19 7 7.5 5) (oval c 23 9 4 2.5) (box i 19 4 2 3) (dot 19 4 c) (dot 26 7 i) (path i 1 21 10 26 10)
  (poly d 13 5 9 1 14 2 13 0 18 2) (poly d 9 14 6 11 11 11) (poly d 21 20 26 18 23 23) (poly d 12 18 9 19 13 21)
  (loop for (x y) in '((9 27) (13 28) (17 27) (20 23) (17 19)) do (box c x y 2 2))
  (inked))

(deffigure patchling (#xD8A878 #xF8ECD8 #x38A090 #xF8C840)
  (poly c 11 17 2 7 0 11 2 20 10 23) (poly c 20 17 29 7 31 11 29 20 21 23) (line d 3 11 9 18) (line d 28 11 22 18) (line d 3 16 9 20) (line d 28 16 22 20)
  (poly a 11 9 9 0 11 0 14 7) (poly a 17 7 19 0 22 0 20 9) (line b 11 2 12 6) (line b 20 2 19 6)
  (path a 3 20 28 26 28 29 24) (oval a 15.5 23 6.5 7) (oval b 15.5 24 4 5)
  (box d 17 21 4 4) (dot 18 22 i) (dot 20 24 i) (box c 11 25 3 3)
  (oval a 15.5 12 6.5 6) (oval b 15.5 15 3.5 2.5) (oval d 12 11 2) (oval d 19 11 2) (box i 12 10 1 3) (box i 19 10 1 3) (box i 15 13 2 1) (path i 1 14 15 15 16 16 16 17 15)
  (box a 10 29 5 2) (box a 17 29 5 2)
  (inked))

(defconst +shapes+ 11)                          ; Fen and the ten

;;; ---- the others ---------------------------------------------------------------------------------------------------------------------------------

(deffigure ash (#xF0C8A0 #xC8C8D8 #x505878 #xE8E0C8)
  (poly c 8 30 9 18 22 18 23 30) (box d 14 18 3 6) (box i 15 19 1 5)
  (oval a 15.5 11 5.5 6.5) (box b 9 9 2 6) (box b 20 9 2 6) (poly b 11 14 20 14 18 17 13 17)
  (box c 10 0 11 6) (box c 7 6 17 2) (box d 10 4 11 1)
  (rim i 10 10 5 4) (rim i 16 10 5 4) (dot 12 12 i) (dot 18 12 i) (box i 15 11 1 1)
  (poly d 6 22 16 24 16 30 6 28) (poly d 25 22 16 24 16 30 25 28) (line i 16 24 16 29) (line c 8 25 14 26) (line c 18 26 23 25) (line c 8 27 14 28)
  (box a 5 24 2 3) (box a 25 24 2 3)
  (box i 10 30 4 1) (box i 17 30 4 1)
  (inked))

(deffigure ruckle (#xE0B088 #xE8E8D8 #x508038 #xE85848)
  (poly c 5 30 8 17 23 17 26 30) (oval c 15.5 27 11 4) (box d 9 24 2 2) (box d 20 27 2 2) (box d 14 28 2 2)
  (oval b 15.5 11 8 4.9) (oval a 15.5 11 5 4.6) (box c 9 16 14 3)
  (box i 13 10 1 2) (box i 18 10 1 2) (path i 1 13 13 15 14 17 14 18 13)
  (oval d 15.5 5 11 4.5) (box d 5 5 22 2) (oval b 10 4 1.6) (oval b 17 2.5 1.6) (oval b 23 4.5 1.4)
  (box a 5 23 3 2) (box a 23 23 3 2)
  (inked))

(deffigure isk (#xA06840 #xF0E8D8 #x2850A0 #xF0B838)
  (poly c 8 30 9 18 22 18 23 30) (box d 15 19 1 9) (dot 13 21 d) (dot 13 24 d) (dot 18 21 d) (dot 18 24 d) (box b 11 18 10 2)
  (oval b 15.5 12 7 7) (box b 8 13 2 9) (box b 22 13 2 9) (oval a 15.5 12.5 5 5.5)
  (box i 13 12 2 2) (box i 18 12 1 2) (path i 1 13 16 15 17 18 15) (line i 11 10 15 11)
  (poly c 4 8 9 3 15 1 22 3 27 8 22 7 9 7) (box d 9 7 14 1) (box d 14 3 4 3)
  (path c 3 8 19 4 17 3 11) (box a 2 8 3 3) (path c 3 22 19 26 24) (box a 26 24 3 3)
  (box i 9 30 5 1) (box i 17 30 5 1)
  (inked))

(deffigure dob (#xD8E0E8 #x8898A8 #xE89030 #xC06030)
  (path c 1 13 26 13 30 10 30) (path c 1 19 26 19 30 16 30)
  (poly b 18 14 31 17 31 20 22 25) (oval b 16 20 9 6.5) (oval a 14 19 8 6) (oval a 11 10 6)
  (poly c 6 9 0 12 1 14 7 13) (oval c 11 8.5 2.6) (box i 10 8 2 2)
  (path b 1 14 18 18 22 26 20) (path i 1 13 17 20 16 27 18) (dot 9 17 b) (dot 9 21 b) (dot 13 23 b) (dot 14 12 b)
  (box d 9 2 6 2) (box c 11 0 2 3)
  (inked))

(deffigure sallow (#xE88038 #xF8F0E0 #x7848A8 #xF0C850)
  (path a 4 23 28 27 24 27 17) (oval b 28 15 2.4)
  (poly c 8 30 10 18 21 18 24 30) (box d 15 20 1 10) (dot 13 23 d) (dot 13 26 d) (poly b 11 18 20 18 15.5 23)
  (poly a 5 9 6 0 13 5) (poly a 26 9 25 0 18 5) (poly i 8 6 8 3 11 5) (poly i 23 6 23 3 20 5)
  (poly a 5 9 9 4 22 4 26 9 20 16 15.5 20 11 16) (poly b 6 11 13 13 15.5 19 11 16) (poly b 25 11 18 13 15.5 19 20 16)
  (box i 11 9 2 3) (box i 18 9 2 3) (box i 14 17 3 2)
  (box a 7 23 3 3) (box a 21 23 3 3) (box i 11 30 3 1) (box i 17 30 3 1)
  (inked))

(deffigure crumb (#xF07850 #xB84030 #xF4F0E8 #x5088C8)
  (path c 2 24 20 28 21 28 26 23 28) (poly c 6 17 25 17 23 29 9 29) (box d 7 19 18 2) (box c 10 30 12 1) (path i 1 18 17 16 20 18 23)
  (oval a 15.5 13 7 5) (line a 12 9 12 5) (line a 19 9 19 5) (oval c 12 4 1.8) (oval c 19 4 1.8) (dot 12 4 i) (dot 19 4 i)
  (path i 1 14 13 15 14 16 14 17 13) (box b 9 15 13 2)
  (oval a 4 11 3.4) (oval a 27 11 3.4) (box nil 3 7 2 4) (box nil 26 7 2 4) (path b 2 6 14 9 16) (path b 2 25 14 22 16)
  (inked))

(deffigure tide (#x90E0F0 #x3890C8 #xE8FFFF #xF8E090)
  (path b 6 22 24 27 19 25 12) (poly a 21 12 25 6 27 10 31 9 28 15) (oval b 14 21 13.5 9.5) (oval a 13 19 12 8.5) (oval c 11 25 8 3.5)
  (box i 5 17 3 4) (box i 15 17 3 4) (dot 5 17 c) (dot 15 17 c) (path i 1 9 22 11 23 13 22)
  (oval d 11 9 2) (box d 11 11 1 2) (loop for (x y) in '((20 16) (23 19) (21 22) (18 13)) do (box d x y 2 1))
  (box b 8 28 6 2)
  (inked))

(defun figure (name) (or (position name *figures* :key #'first :test #'string=) (error "Nobody is called ~S" name)))

;;; ---- tables ------------------------------------------------------------------------------------------------------------------------------------

(defparameter *figure-tables*                   ; the bytes of each, and of each sprite its palette, 0 or 1, or 2 if there is nothing
  (loop for (nil palettes . canvas) in *figures*
        collect (let ((bytes nil) (which nil))
                  (setq *canvas* canvas *wide* 32 *high* 32)
                  (dotimes (y 4)
                    (dotimes (x 4)
                      (let* ((heap (tile-heap (* 8 x) (* 8 y))) (first (loss heap (cdr (first palettes)))) (second (loss heap (cdr (second palettes)))) (n (if (<= first second) 0 1)))
                        (push (tile-bytes (* 8 x) (* 8 y) (nth n palettes)) bytes) (push (if heap n 2) which))))
                  (list (apply #'append (nreverse bytes)) (nreverse which)))))
(defconst +figures+ (length *figures*))
(defdata figure-art u8 (loop for (bytes) in *figure-tables* append bytes))
(defdata figure-cells (array u8 +figures+ 16) (loop for (nil which) in *figure-tables* append which))
(defdata figure-colors (array u8 +figures+ 16)
  (loop for (nil palettes) in *figures* append (loop for (nil . colors) in palettes append (apply #'color-bytes "#000000" (mapcar #'rgb-list colors)))))
