;;;; music.lisp -- the tunes, written for the game, and the player: a tune, chords, a bass and drums.

(in-package :gb-user)

(defun chord-tones (name)
  "Semitones above C of the root, third and fifth; AM is a minor and A is major."
  (let* ((minor (char= (char name (1- (length name))) #\m)) (root (string-right-trim "m" name))
         (base (+ (cdr (assoc (char root 0) '((#\c . 0) (#\d . 2) (#\e . 4) (#\f . 5) (#\g . 7) (#\a . 9) (#\b . 11)))) (if (find #\# root) 1 0))))
    (list base (+ base (if minor 3 4)) (+ base 7))))
(defparameter *songs*
  ;; frames for an eighth, the tune, a chord for each bar, the bass and the chords as (tone octave length) with the tones 0, 1 and 2 of the
  ;; chord and R for a rest, and the drums of a bar: K, S and H, one for each eighth.
  '((13 "a4:3 b4:1 c5:2 e5:4 d5:2 c5:3 b4:1 a4:2 g4:6 f4:2 a4:2 d5:2 c5:4 a4:2 b4:3 a4:1 g#4:2 b4:6 a4:3 b4:1 c5:2 e5:4 g5:2 f5:3 e5:1 c5:2 e5:6 d5:2 f5:2 a5:2 g#5:3 e5:1 b4:2 a4:6 r:6"
         "am am f c dm am e e am am f c dm e am am" ((0 0 6)) ((0 1 1) (1 1 1) (2 1 1) (1 1 1) (2 1 1) (1 1 1)) "......")
    (8 "c5:2 g4:1 c5:1 e5:3 d5:1 d5:2 b4:1 d5:1 g5:4 e5:2 c5:1 e5:1 a5:3 g5:1 f5:2 e5:1 d5:1 c5:4 e5:3 d5:1 c5:2 g4:2 b4:2 d5:2 g5:3 f5:1 a4:2 c5:1 f5:1 e5:2 d5:2 d5:6 r:2 a5:3 g5:1 e5:2 c5:2 g5:3 e5:1 b4:4 a4:2 c5:2 f5:2 a5:2 g5:6 r:2 f5:2 d5:1 f5:1 a5:3 f5:1 g5:2 f5:1 e5:1 d5:2 b4:2 c5:3 g4:1 e5:2 d5:2 c5:6 r:2"
       "c g am f c g f g am em f c dm g c c" ((0 0 2) (0 0 1) (0 0 1) (2 0 2) (2 0 2)) ((r 0 1) (1 1 1) (2 1 1) (1 1 1) (r 0 1) (1 1 1) (2 1 1) (1 1 1)) "K.HHS.HH")
    (7 "e4:1 r:1 e4:1 g4:1 b4:2 a#4:2 b4:1 r:1 b4:1 a4:1 g4:2 f#4:2 c5:3 b4:1 g4:2 e4:2 f#4:2 d#4:2 b3:4 e4:1 r:1 e4:1 g4:1 b4:2 e5:2 d5:1 c5:1 b4:2 g4:2 b4:2 c5:2 a4:2 e5:3 c5:1 b4:6 r:2"
       "em em c b em em am b" ((0 0 1) (0 0 1) (r 0 1) (0 0 1) (0 0 1) (r 0 1) (2 0 1) (0 0 1)) ((0 1 1) (r 0 1) (1 1 1) (r 0 1) (2 1 1) (r 0 1) (1 1 1) (r 0 1)) "K.KHS.KH")
    (14 "a4:3 g4:1 f4:2 c5:2 g4:6 r:2 f4:3 g4:1 a4:2 d5:2 c5:3 a#4:1 a#4:4 a4:3 a#4:1 c5:2 f5:2 e5:3 d5:1 c5:4 d5:2 c5:1 a#4:1 a4:2 g4:2 g4:6 r:2"
        "f c dm a# f c a# c" ((0 0 4) (2 0 4)) ((0 1 1) (2 1 1) (1 1 1) (2 1 1) (0 1 1) (2 1 1) (1 1 1) (2 1 1)) "........")
    (11 "d4:4 f4:2 e4:2 d4:2 a4:4 g#4:2 a#4:4 a4:2 f4:2 e4:4 c#4:4 d4:4 f4:2 a4:2 a#4:3 a4:1 g4:4 a4:2 c#5:2 e5:2 g5:2 a4:6 r:2"
        "dm dm a# a dm gm a a" ((0 0 6) (2 0 2)) ((r 0 2) (1 1 2) (r 0 2) (2 1 2)) "K.....K.")
    (12 "a4:2 c5:2 f5:3 e5:1 d5:2 b4:2 g4:4 g4:2 b4:2 e5:3 d5:1 c5:6 r:2 f5:3 e5:1 d5:2 a4:2 b4:2 d5:2 g5:4 e5:3 d5:1 c5:2 e5:2 g5:6 r:2 a5:3 g5:1 f5:2 c5:2 g5:3 f5:1 d5:4 e5:2 d5:2 b4:2 g4:2 a4:4 c5:4 d5:2 f5:2 a5:3 g5:1 g5:2 f5:1 d5:1 b4:2 d5:2 c5:8 r:8"
        "f g em am dm g c c f g em am dm g c c" ((0 0 4) (2 0 4)) ((0 1 1) (1 1 1) (2 1 1) (1 1 1) (0 1 1) (1 1 1) (2 1 1) (1 1 1)) "........")
    (6 "a4:2 a4:1 c5:1 e5:3 d5:1 c5:2 a4:2 f5:4 d5:2 b4:1 d5:1 g5:3 f5:1 e5:6 r:2 a5:2 g5:1 e5:1 c5:2 e5:2 f5:3 e5:1 c5:2 a4:2 b4:2 e5:2 g#5:2 b5:2 b5:6 r:2 a5:3 f5:1 d5:4 e5:3 c5:1 a4:4 g#4:2 b4:2 e5:2 d5:2 c5:3 b4:1 a4:4"
       "am f g am am f e e dm am e am" ((0 0 1) (0 0 1) (0 0 1) (0 0 1) (0 0 1) (0 0 1) (2 0 1) (0 0 1)) ((r 0 1) (0 1 1) (1 1 1) (2 1 1) (r 0 1) (2 1 1) (1 1 1) (0 1 1)) "K.HKS.KH")
    (14 "d4:3 f4:1 a4:4 a#4:3 a4:1 f4:4 a4:3 c5:1 f5:4 e5:2 d5:2 c5:4 d5:3 c5:1 a4:4 g4:2 a#4:2 d5:4 c#5:3 b4:1 a4:4 d4:8"
        "dm a# f c dm gm a dm" ((0 0 4) (2 0 2) (0 0 2)) ((r 0 1) (0 1 1) (1 1 1) (2 1 1) (r 0 1) (2 1 1) (1 1 1) (0 1 1)) "........")
    (8 "g4:2 b4:1 d5:1 g5:3 f#5:1 a5:2 f#5:2 d5:4 e5:3 f#5:1 g5:2 b4:2 e5:2 d5:1 c5:1 e5:4 d5:2 b4:1 d5:1 g5:3 a5:1 f#5:2 e5:1 d5:1 a4:4 c5:3 d5:1 e5:2 g5:2 f#5:6 r:2 g5:3 f#5:1 e5:2 b4:2 d#5:2 f#5:2 b4:4 e5:3 g5:1 c5:2 e5:2 d5:6 r:2 c5:2 e5:1 a5:1 g5:2 e5:2 f#5:2 a5:2 d5:4 g5:3 d5:1 b4:2 d5:2 g4:6 r:2"
       "g d em c g d c d em b c g am d g g" ((0 0 1) (0 0 1) (2 0 1) (0 0 1) (0 0 2) (2 0 2)) ((r 0 1) (1 1 1) (r 0 1) (2 1 1) (r 0 1) (1 1 1) (2 1 1) (1 1 1)) "K.HKS.HH")
    (7 "d4:1 r:1 d4:1 f4:1 a4:2 g#4:2 a4:1 r:1 d5:1 c5:1 a#4:2 a4:2 g4:3 a4:1 a#4:2 d5:2 c#5:2 e5:2 a4:4 d5:1 r:1 d5:1 e5:1 f5:2 d5:2 a#4:3 c5:1 d5:2 f5:2 g5:2 d5:2 a#4:2 g4:2 a4:6 r:2"
       "dm dm gm a dm a# gm a" ((0 0 1) (r 0 1) (0 0 1) (0 0 1) (2 0 1) (r 0 1) (0 0 2)) ((0 1 1) (0 1 1) (r 0 1) (1 1 1) (0 1 1) (r 0 1) (2 1 1) (r 0 1)) "KHK.SHKS"))
  "1 the title, 2 our turn, 3 theirs, 4 quiet talk, 5 the Hush, 6 the end, 7 the last battle, 8 by the fire, 9 and 10 the turns from the abbey on.")

(defun note (word)
  "The number of a note and its length: C3 is 1, a rest 0."
  (let* ((colon (position #\: word)) (length (parse-integer word :start (1+ colon))))
    (if (eql (char word 0) #\r)
        (list 0 length)
        (let ((sharp (eql (char word 1) #\#)))
          (list (+ 1 (cdr (assoc (char word 0) '((#\c . 0) (#\d . 2) (#\e . 4) (#\f . 5) (#\g . 7) (#\a . 9) (#\b . 11)))) (if sharp 1 0)
                   (* 12 (- (digit-char-p (char word (if sharp 2 1))) 3)))
                length)))))
(defun words-of (text)
  (loop with start = 0 for end = (position #\Space text :start start) collect (subseq text start end) while end do (setq start (1+ end))))
(defun notes (text) (append (flat (mapcar #'note (words-of text))) (list 255)))
(defun accompaniment (chords pattern)
  (append (loop for c in (words-of chords)
                append (loop for (tone octave length) in pattern
                             append (list (if (numberp tone) (let ((n (+ 1 (nth tone (chord-tones c)) (* 12 octave)))) (if (> n 24) (- n 12) n)) 0) length)))
          (list 255)))
(defparameter *voices*
  (loop for (nil tune chords bass harmony) in *songs*
        append (let ((voices (list (notes tune) (accompaniment chords bass) (accompaniment chords harmony))))
                 (flet ((len (v) (loop for (nil n) on (butlast v) by #'cddr sum n)))
                   (unless (= (len (first voices)) (len (second voices)) (len (third voices))) (error "The voices of ~S have ~S eighths" (subseq tune 0 12) (mapcar #'len voices))))
                 voices)))
(defdata score-notes u8 (flat *voices*))
(defdata voice-start (array u16 11 3) (append '(0 0 0) (running *voices*)) :near t)
(defdata song-tempo u8 (cons 1 (mapcar #'first *songs*)) :near t)
(defdata song-bar u8 (cons 1 (mapcar (lambda (s) (length (sixth s))) *songs*)) :near t)
(defdata song-drums (array u8 11 8) (append (loop repeat 8 collect 0) (loop for s in *songs* append (loop for i below 8 collect (if (< i (length (sixth s))) (position (char (sixth s) i) ".KSH") 0)))) :near t)
(defdata pitch u16 (cons 0 (loop for i below 36 collect (round (- 2048 (/ 131072 (* 130.81 (expt 2 (/ i 12)))))))) :near t)
(defdata wave u8 '(#x02 #x46 #x8A #xCE #xEF #xFF #xFE #xDC #xBA #x98 #x76 #x54 #x32 #x21 #x10 #x00) :near t)

(defram song u8) (defram beat u8) (defram step u8)
(defram voice-at (array u16 3)) (defram voice-left (array u8 3))
(defram effect u8)                              ; frames for which a sound has the first voice and the drums to itself

(defroutine start-song ((n u8))
  (when (/= n song)
    (asm (di))
    (setf song n beat 0 step 0)
    (dotimes (v 3) (setf (aref voice-at v) (aref voice-start n v) (aref voice-left v) 0))
    (setf rnr22 0 rnr24 #x80 rnr30 0 rnr12 0 rnr14 #x80)
    (asm (ei))))

(defroutine next-note ((v u8))
  (let ((n (aref score-notes (aref voice-at v))))
    (when (= n 255)
      (setf (aref voice-at v) (aref voice-start song v))
      (setf n (aref score-notes (aref voice-at v))))
    (setf (aref voice-left v) (aref score-notes (+ (aref voice-at v) 1)))
    (incf (aref voice-at v) 2)
    (when (> n 0)
      (let ((f (aref pitch n)))
        (case v
          (0 (setf rnr21 #x80 rnr22 #x83 rnr23 (lo f) rnr24 (logior #x80 (hi f))))
          (1 (setf rnr30 #x80 rnr31 0 rnr32 #x40 rnr33 (lo f) rnr34 (logior #x80 (hi f))))
          (t (when (= effect 0) (setf rnr10 0 rnr11 #x40 rnr12 #x31 rnr13 (lo f) rnr14 (logior #x80 (hi f))))))))))

(defram on-field bool)                          ; are sprites hidden behind the panel at the bottom?
(defroutine every-frame () (:interrupt vblank)
  "Whatever else the game is doing."
  (when on-field (setf rlcdc (logior rlcdc 2)))
  (when (> effect 0) (decf effect))
  (when (/= song 0)
    (if (> beat 0)
        (decf beat)
        (progn
          (setf beat (- (aref song-tempo song) 1))
          (when (= effect 0)
            (case (aref song-drums song step)
              (1 (setf rnr41 0 rnr42 #x91 rnr43 #x57 rnr44 #x80))
              (2 (setf rnr41 0 rnr42 #x71 rnr43 #x42 rnr44 #x80))
              (3 (setf rnr41 0 rnr42 #x31 rnr43 #x11 rnr44 #x80))))
          (incf step) (when (= step (aref song-bar song)) (setf step 0))
          (dotimes (v 3)
            (when (= (aref voice-left v) 0) (next-note v))
            (decf (aref voice-left v)))))))

(defroutine load-wave ()
  (setf rnr30 0)
  (dotimes (i 16) (poke (+ #xFF30 (u16 i)) (aref wave i))))

;;; ---- sounds --------------------------------------------------------------------------------------------------------------------------------------

(defroutine tone ((n u8) (decay u8))
  "Note N of the scale in PITCH."
  (let ((f (aref pitch n))) (setf effect 10 rnr10 0 rnr11 #x80 rnr12 (logior #xC0 decay) rnr13 (lo f) rnr14 (logior #x80 (hi f)))))
(defroutine noise ((kind u8) (decay u8)) (setf effect 10 rnr41 0 rnr42 (logior #xD0 decay) rnr43 kind rnr44 #x80))
(defroutine beep-move () (tone 29 1))
(defroutine beep-on () (tone 34 2))
(defroutine beep-off () (tone 22 2))
