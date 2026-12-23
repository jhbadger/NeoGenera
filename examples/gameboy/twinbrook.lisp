;;;; twinbrook.lisp -- Snow Depth at Twinbrook: an action adventure after the novel by Violet G. Smith, in a 128 KB cartridge with saves.
;;;;
;;;; Load it from the main directory of NeoGenera and write the ROM with (gb:write-rom "twinbrook.gb").  The arrows walk; A talks, reads and swings the ruler; B throws the tennis ball,
;;;; once it is found; START says what to do next.  Facing a snow board or the logbook, A measures the snow, and that saves the game.
;;;;
;;;; The player's booklet is twinbrook/manual.pdf, made from twinbrook/manual/manual.html by make-pdf.swift beside it (macOS).
;;;;
;;;; The file has five parts: the pictures, the words, the places, the engine, and the story, which ties them together.  Pictures come
;;;; from the PNG files in the directory twinbrook/.  Words, places, pictures and music are tables; most of them go to other banks.

(in-package :gb-user)

(defgame twinbrook :title "TWINBROOK" :size 128)

;;; ==== pictures ===================================================================================================================
;;; The game loads its tiles itself, because it shows several times 128.  Where they go:
;;;   0-15 the hero   16-31 the face of who is talking   32-127 letters   128-151 things that are always there
;;;   152-191 who else is in the room   192-255 the ground.   A story picture takes everything but the letters.

(defparameter *pictures* "examples/gameboy/twinbrook/" "Where the PNG files are.")

(defun picture (name) (read-png-file (concatenate 'string *pictures* name ".png")))

(defun shade (image x y)
  "0 for the lightest of four shades, 3 for the darkest."
  (- 3 (ash (logand (image-pixel image x y) 255) -6)))

(defun tile-bytes (image left top)
  "The 16 bytes of the tile of IMAGE at LEFT, TOP."
  (loop for y below 8
        append (let ((lo 0) (hi 0))
                 (dotimes (x 8)
                   (let ((s (shade image (+ left x) (+ top y)))) (setq lo (+ lo lo (logand s 1)) hi (+ hi hi (ash s -1)))))
                 (list lo hi))))

(defun picture-tiles (image left top width height)
  "The tiles of a part of IMAGE, WIDTH by HEIGHT tiles, row by row: a list of lists of bytes."
  (loop for y below height append (loop for x below width collect (tile-bytes image (+ left (* 8 x)) (+ top (* 8 y))))))

(defparameter *sheets*
  '(tim tamsin carry lanyard crow drift rat outlier null pell sartori fergus priya kerensa pym lorraine fishman shopgirl loomis mother
    neighbour denning asleep i-ruler i-bun i-key i-flour i-butter i-salmon i-sweater i-sock i-book i-ball i-flask i-laptop i-basket
    raccoon blank van)
  "The rows of people.png, each four pictures of 16 by 16.")
(defun sheet (name) (or (position name *sheets* :test #'string=) (error "No sheet is called ~S" name)))

(defdata people-art (array u8 39 256)
  (let ((image (picture "people")))
    (loop for i below (length *sheets*)
          append (loop for frame below 4 append (apply #'append (picture-tiles image (* 16 frame) (* 16 i) 2 2))))))

(defparameter *speakers*
  '(tim tamsin pell sartori fergus priya kerensa pym lorraine fishman loomis denning lanyard shopgirl mother neighbour)
  "The faces of faces.png.")
(defdata face-art (array u8 16 256)
  (let ((image (picture "faces"))) (loop for i below 16 append (apply #'append (picture-tiles image (* 32 i) 0 4 4)))))

(defdata icon-art u8 (apply #'append (picture-tiles (picture "icons") 0 0 22 1)))
(defconst +heart+ 128) (defconst +no-heart+ 129) (defconst +blade+ 130) (defconst +ball+ 134) (defconst +key+ 135)
(defconst +frame+ 136)                  ; corners and edges of the text box: 8 tiles
(defconst +more+ 144) (defconst +flake+ 145) (defconst +bun+ 146)
(defconst +cast+ 152) (defconst +ground+ 192)

;; The story pictures, 160 by 64, in two tables because one can have only 16 KB.
(defparameter *scenes* '(courtyard couch feast platform notebook heart convoy sisters peacocks envelope blossoms))
(defun scene (name) (or (position name *scenes* :test #'string=) (error "No picture is called ~S" name)))
(defun scene-bytes (from to)
  (let ((image (picture "scenes"))) (loop for i from from below to append (apply #'append (picture-tiles image 0 (* 64 i) 20 8)))))
(defdata scenes-1 (array u8 6 2560) (scene-bytes 0 6))
(defdata scenes-2 (array u8 5 2560) (scene-bytes 6 11))

;; The title is a whole screen.  Many of its tiles are the same, and what is left is fewer than 256.
(defparameter *title*
  (let ((seen nil) (map nil))
    (dolist (tile (picture-tiles (picture "title") 0 0 20 18))
      (unless (member tile seen :test #'equal) (setq seen (append seen (list tile))))
      (push (position tile seen :test #'equal) map))
    (assert (<= (length seen) 256))
    (list seen (nreverse map))))
(defdata title-art u8 (apply #'append (first *title*)))
(defdata title-map u8 (second *title*))

;;; ---- the ground ----------------------------------------------------------------------------------------------------------------------

(defparameter *ground-names*
  '(snow snow2 path pine drift brick window roof door fence hole track board holly car-l car-r steps street line manhole library glass
    awning arch gate hedge lamp fig mailbox stone floor wall wall-window books couch-l couch-r table stove fridge bed radiator logbook
    tree rug shelf fishcase stairs indoor-door mat concrete drainwall water ladder lock shutter switch switch-on rubble data-floor
    data-wall void table-row port carpet chair plant clock cart grass petals walk basin cherry-1 cherry-2 cherry-3 cherry-4)
  "The pictures of tiles.png, sixteen to a row.")

;; What a piece of ground does.
(defparameter *kinds* '(open solid breaks low door lock shutter switch board))
(defconst +open+ 0) (defconst +solid+ 1) (defconst +breaks+ 2) (defconst +low+ 3) (defconst +door+ 4) (defconst +lock+ 5)
(defconst +shutter+ 6) (defconst +switch+ 7) (defconst +board+ 8)

;; The areas: name, song, and for each letter in the maps a picture and a kind.  The first letter must be open ground, which is what
;; something broken or unlocked leaves; the second, where there is a switch, is the switch after it was hit.
(defparameter *areas*
  '((court "HALPINE COURT" 1
     (#\. snow open) (#\, snow2 open) (#\: path open) (#\% steps open) (#\T pine solid) (#\* drift breaks) (#\w brick solid)
     (#\W window solid) (#\r roof solid) (#\D door door) (#\f fence solid) (#\F hole solid) (#\= track low) (#\B board board)
     (#\H holly solid) (#\c car-l solid) (#\C car-r solid))
    (street "TWINBROOK" 1
     (#\. snow open) (#\, snow2 open) (#\s street open) (#\- line open) (#\T pine solid) (#\* drift breaks) (#\w brick solid)
     (#\W window solid) (#\r roof solid) (#\D door door) (#\m manhole door) (#\l library solid) (#\g glass solid) (#\a awning solid)
     (#\U arch door) (#\G gate solid) (#\b hedge solid) (#\B board board))
    (country "" 5
     (#\. snow open) (#\, snow2 open) (#\: path open) (#\T pine solid) (#\* drift breaks) (#\S stone solid) (#\W window solid)
     (#\r roof solid) (#\D door door) (#\Y fig solid) (#\L lamp solid) (#\B board board) (#\c car-l solid) (#\C car-r solid))
    (shops "" 2
     (#\_ floor open) (#\w wall solid) (#\q shelf solid) (#\Q fishcase low) (#\t table low) (#\x tree solid) (#\M mat door))
    (home "" 1
     (#\_ floor open) (#\w wall solid) (#\n wall-window solid) (#\k books solid) (#\c couch-l low) (#\C couch-r low) (#\t table low)
     (#\e stove solid) (#\i fridge solid) (#\d bed low) (#\h radiator low) (#\L logbook board) (#\x tree solid) (#\u rug open)
     (#\s stairs door) (#\D indoor-door door) (#\M mat door))
    (drains "STORM DRAINS" 3
     (#\_ concrete open) (#\x switch-on solid) (#\w drainwall solid) (#\~ water low) (#\D ladder door) (#\K lock lock)
     (#\U shutter shutter) (#\X switch switch) (#\* rubble breaks) (#\B board board))
    (data "THE SERVER" 4
     (#\_ data-floor open) (#\x switch-on solid) (#\w data-wall solid) (#\~ void low) (#\D port door) (#\K lock lock)
     (#\U shutter shutter) (#\X switch switch) (#\* rubble breaks) (#\t table-row solid) (#\B board board))
    (rest-home "CATOCTIN REST" 5
     (#\_ carpet open) (#\x switch-on solid) (#\w wall solid) (#\n wall-window solid) (#\D indoor-door door) (#\s stairs door)
     (#\K lock lock) (#\U shutter shutter) (#\X switch switch) (#\* cart breaks) (#\h chair low) (#\p plant low) (#\k clock solid)
     (#\t table low) (#\d bed low) (#\M mat door) (#\B board board))
    (basin "THE TIDAL BASIN" 7
     (#\. walk open) (#\g grass open) (#\p petals open) (#\~ basin low) (#\1 cherry-1 solid) (#\2 cherry-2 solid) (#\3 cherry-3 solid)
     (#\4 cherry-4 solid) (#\B board board))))
(defconst +areas+ 9)
(defconst +pieces+ 20)                  ; the most letters an area can have

(defun area (name) (or (position name *areas* :key #'first) (error "No area is called ~S" name)))
(defun legend (area) (cdddr (nth (area area) *areas*)))
(defun piece (area letter)
  (or (position letter (legend area) :key #'first) (error "No ground in ~S is written ~S" area letter)))

(defparameter *area-tables*
  ;; for each area its tiles, each once, and the four tiles of each piece of ground
  (let ((image (picture "tiles")))
    (loop for area in *areas*
          collect (let ((tiles nil) (pieces nil))
                    (assert (<= (length (cdddr area)) 20))
                    (loop for (nil name) in (cdddr area)
                          do (let ((n (or (position name *ground-names*) (error "No ground is called ~S" name))))
                               (dolist (tile (picture-tiles image (* 16 (mod n 16)) (* 16 (floor n 16)) 2 2))
                                 (unless (member tile tiles :test #'equal) (setq tiles (append tiles (list tile))))
                                 (push (+ 192 (position tile tiles :test #'equal)) pieces))))
                    (when (> (length tiles) 64) (error "The area ~A needs ~D tiles and can have 64" (first area) (length tiles)))
                    (list tiles (nreverse pieces))))))

(defun filled (list n &optional (with 0)) (append list (make-list (- n (length list)) :initial-element with)))

(defdata area-art (array u8 +areas+ 1024) (loop for (tiles) in *area-tables* append (filled (apply #'append tiles) 1024)))
(defdata area-piece (array u8 +areas+ 80) (loop for (nil pieces) in *area-tables* append (filled pieces 80)))
(defdata area-kind (array u8 +areas+ +pieces+)
  (loop for area in *areas* append (filled (loop for (nil nil kind) in (cdddr area) collect (position kind *kinds*)) 20)))
(defdata area-song u8 (mapcar #'third *areas*))

(load (concatenate 'string *pictures* "story.lisp"))
(load (concatenate 'string *pictures* "places.lisp"))
(load (concatenate 'string *pictures* "music.lisp"))
(load (concatenate 'string *pictures* "engine.lisp"))
