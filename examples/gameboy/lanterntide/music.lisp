;;;; music.lisp -- the tunes, written for the game, and the player.

(in-package :gb-user)

(defparameter *songs*
  ;; frames for an eighth, the tune, and the bass.  A note is a letter, # for a sharp, an octave, and its length in eighths after a
  ;; colon; r is a rest.  Both voices begin again together.
  '((0 "" "")
    ;; 1: a lantern waltz, for the title, the sky and the dawn
    (12 "a4:2 c5:2 e5:2 d5:4 c5:2 b4:2 g4:2 b4:2 a4:6 a4:2 c5:2 e5:2 g5:4 e5:2 d5:2 b4:2 e5:2 c5:6 f5:4 e5:2 d5:2 c5:2 d5:2 e5:4 c5:2 a4:6 b4:2 c5:2 d5:2 c5:2 b4:2 g#4:2 a4:6 r:6"
        "a3:2 c4:2 e4:2 g3:2 b3:2 d4:2 g3:2 b3:2 d4:2 a3:2 e4:2 c4:2 a3:2 c4:2 e4:2 c3:2 g3:2 e3:2 g3:2 b3:2 d4:2 c3:2 g3:2 e3:2 f3:2 a3:2 c4:2 d3:2 f3:2 a3:2 c3:2 g3:2 e3:2 a3:2 c4:2 e4:2 g3:2 b3:2 d4:2 e3:2 g#3:2 b3:2 a3:2 e4:2 c4:2 a3:2 e3:2 c3:2")
    ;; 2: in the town, where somebody is always up to something
    (9 "g4:1 r:1 b4:1 d5:1 g5:2 d5:2 e5:1 r:1 c5:1 e5:1 d5:4 c5:1 b4:1 a4:1 c5:1 b4:2 g4:2 a4:1 b4:1 a4:1 f#4:1 d4:4 g4:1 r:1 b4:1 d5:1 g5:2 d5:2 e5:1 r:1 c5:1 e5:1 d5:4 c5:1 d5:1 e5:1 c5:1 b4:2 d5:2 a4:2 f#4:2 g4:4 e5:3 d5:1 c5:2 e5:2 d5:3 c5:1 b4:4 c5:1 b4:1 a4:2 b4:1 a4:1 g4:2 a4:4 d5:2 r:2"
       "g3:2 d3:2 g3:2 d3:2 c3:2 e3:2 g3:2 d3:2 a3:2 d3:2 g3:2 d3:2 d3:2 a3:2 d3:4 g3:2 d3:2 g3:2 d3:2 c3:2 e3:2 g3:2 d3:2 a3:2 e3:2 g3:2 b3:2 d3:2 a3:2 g3:4 c3:2 g3:2 c3:2 g3:2 g3:2 d3:2 g3:2 d3:2 a3:2 d3:2 g3:2 e3:2 d3:2 a3:2 d3:4")
    ;; 3: out in the dark
    (16 "e4:2 g4:1 b4:3 c5:2 b4:1 g4:3 a4:2 c5:1 e5:3 d#5:3 b4:3 e5:2 d5:1 b4:3 c5:2 a4:1 f#4:3 g4:2 f#4:1 d#4:3 e4:6"
        "e3:3 b3:3 c3:3 g3:3 a3:3 e3:3 b3:6 g3:3 d3:3 a3:3 c4:3 b3:3 b3:3 e3:6")))

(defun note (word)
  "The number of a note and its length: C3 is 1, a rest 0."
  (let* ((colon (position #\: word)) (length (parse-integer word :start (1+ colon))))
    (if (eql (char word 0) #\r)
        (list 0 length)
        (let ((sharp (eql (char word 1) #\#)))
          (list (+ 1 (cdr (assoc (char word 0) '((#\c . 0) (#\d . 2) (#\e . 4) (#\f . 5) (#\g . 7) (#\a . 9) (#\b . 11)))) (if sharp 1 0)
                   (* 12 (- (digit-char-p (char word (if sharp 2 1))) 3)))
                length)))))
(defun notes (voice)
  "The notes of a VOICE, ended by 255."
  (append (loop with start = 0
                for end = (position #\Space voice :start start)
                unless (string= voice "") append (note (subseq voice start end))
                while end do (setq start (1+ end)))
          (list 255)))
(dolist (song *songs*)
  (flet ((len (voice) (loop for (nil n) on (butlast (notes voice)) by #'cddr sum n)))
    (unless (= (len (second song)) (len (third song))) (error "The bass of ~S has ~D eighths, and the tune ~D" (subseq (second song) 0 12) (len (third song)) (len (second song))))))
(defparameter *score*
  (let ((all nil) (starts nil))
    (dolist (song *songs*) (dolist (voice (cdr song)) (push (length all) starts) (setq all (append all (notes voice)))))
    (list all (nreverse starts))))
(defdata score-notes u8 (first *score*) :near t)
(defdata voice-start (array u16 4 2) (second *score*) :near t)
(defdata song-tempo u8 (mapcar #'first *songs*) :near t)
(defdata pitch u16 (cons 0 (loop for i below 36 collect (round (- 2048 (/ 131072 (* 130.81 (expt 2 (/ i 12)))))))) :near t)
(defdata wave u8 '(#x01 #x35 #x79 #xBD #xDE #xFF #xFE #xED #xDB #x97 #x53 #x10 #x00 #x00 #x00 #x00))

(defram song u8)
(defram beat u8)                                ; frames left of this eighth
(defram voice-at (array u16 2))
(defram voice-left (array u8 2))                ; eighths left of this note

(defroutine start-song ((n u8))
  (when (/= n song)
    (asm (di))
    (setf song n beat 0)
    (dotimes (v 2) (setf (aref voice-at v) (aref voice-start n v) (aref voice-left v) 0))
    (setf rnr22 0 rnr24 #x80 rnr30 0)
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
        (if (= v 0)
            (setf rnr21 #x80 rnr22 #x73 rnr23 (lo f) rnr24 (logior #x80 (hi f)))
            (setf rnr30 #x80 rnr31 0 rnr32 #x40 rnr33 (lo f) rnr34 (logior #x80 (hi f))))))))

(defroutine play-song () (:interrupt vblank)
  "In every frame, whatever else the game is doing."
  (when (/= song 0)
    (if (> beat 0)
        (decf beat)
        (progn
          (setf beat (- (aref song-tempo song) 1))
          (dotimes (v 2)
            (when (= (aref voice-left v) 0) (next-note v))
            (decf (aref voice-left v)))))))

(defroutine load-wave ()
  (setf rnr30 0)
  (dotimes (i 16) (poke (+ #xFF30 (u16 i)) (aref wave i))))
