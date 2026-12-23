;;;; twinbrook.lisp -- Snow Depth at Twinbrook: an action adventure after the novel by Violet G. Smith, in a 128 KB cartridge with saves.
;;;;
;;;; Load it from the main directory of NeoGenera and write the ROM with (gb:write-rom "twinbrook.gb").  The arrows walk; A talks, reads and swings the ruler; B throws the tennis ball,
;;;; once it is found; START says what to do next.  Facing a snow board or the logbook, A measures the snow, and that saves the game.
;;;;
;;;; The player's booklet is twinbrook/manual.pdf, made from twinbrook/manual/manual.html by make-pdf.swift beside it (macOS).
;;;;
;;;; On a Game Boy Color it is in colour.  The colours are in *GROUND-COLORS*, *SPRITE-COLORS* and *SHEET-COLORS* here, and in twinbrook/colors.lisp.
;;;;
;;;; The file has five parts: the pictures, the words, the places, the engine, and the story, which ties them together.  Pictures come
;;;; from the PNG files in the directory twinbrook/.  Words, places, pictures and music are tables; most of them go to other banks.

(in-package :gb-user)

(defgame twinbrook :title "TWINBROOK" :size 128 :color t)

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

(load (concatenate 'string *pictures* "colors.lisp"))

;;; In colour, the background has these palettes: 0 the letters and the ball, 1 the hearts, 2-5 the ground, 6 and 7 the face of who is talking.
;;; Those of the sprites are always the same, except the first, which has the colour of the snow, or in April of petals.
(defpalette default "#FFFFFF" "#C8E060" "#70A028" "#000000")
(defpalette scarlet (:only background) "#FFFFFF" "#E07878" "#C82038" "#181018")

(defparameter *sprite-colors*
  '((snowy  "#FFFFFF" "#D0E8F8" "#6890C8" "#182848") (blue "#FFFFFF" "#F8C8A0" "#3868C8" "#181020")
    (red    "#FFFFFF" "#F8C8A0" "#D03840" "#181020") (green "#FFFFFF" "#F8E0A8" "#489038" "#101C10")
    (purple "#FFFFFF" "#E0B8F0" "#8848B0" "#201030") (orange "#FFFFFF" "#F8C8A0" "#D07028" "#281018")
    (grey   "#FFFFFF" "#C8C8D0" "#707080" "#181820") (hit "#FFFFFF" "#FFFFFF" "#F8A090" "#C02020"))
  "The palettes of the sprites, 0 to 7; the last is for something that was just hit.")
(defun sprite-color (name) (or (position name *sprite-colors* :key #'first) (error "Sprites have no colour ~S" name)))
(defconst +struck+ (+ #x10 (sprite-color 'hit)))        ; flags: +PALETTE-1+ for the greys, and the palette in colour

(defparameter *sheet-colors*
  '((tim blue) (tamsin orange) (carry blue orange) (lanyard blue grey) (crow orange) (drift snowy) (rat grey) (outlier purple) (null snowy)
    (pell blue purple) (sartori orange grey) (fergus orange green) (priya red snowy) (kerensa orange snowy) (pym grey blue)
    (lorraine orange red) (fishman blue snowy) (shopgirl orange purple) (loomis blue green) (mother blue red) (neighbour blue green)
    (denning orange grey) (asleep orange blue) (i-ruler orange) (i-bun orange) (i-key orange) (i-flour snowy) (i-butter orange) (i-salmon red)
    (i-sweater red) (i-sock blue) (i-book green) (i-ball green) (i-flask red) (i-laptop grey) (i-basket orange)
    (raccoon grey) (blank purple) (van grey))
  "The colours of the people and things of people.png: of the upper and of the lower half, or of both.")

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

(defdata people-color (array u8 39 2)
  (loop for name in *sheets*
        append (destructuring-bind (upper &optional (lower upper)) (or (cdr (assoc name *sheet-colors*)) (error "~S has no colour" name))
                 (list (sprite-color upper) (sprite-color lower)))))
(defdata sprite-colors u8 (loop for (nil . colors) in *sprite-colors* append (apply #'color-bytes colors)))

(defun palette-numbers (rows) (map 'list #'digit-char-p (apply #'concatenate 'string rows)))
(defun picture-colors (table)
  "The bytes of all palettes in TABLE."
  (loop for (nil palettes) in table append (loop for p in palettes append (apply #'color-bytes p))))
(defdata face-art-2 (array u8 16 256)           ; the faces in colour
  (let ((image (picture "faces-color"))) (loop for i below 16 append (apply #'append (picture-tiles image (* 32 i) 0 4 4)))))
(defdata face-colors (array u8 16 16) (picture-colors *face-colors*))
(defdata face-palettes (array u8 16 16) (loop for (nil nil . rows) in *face-colors* append (palette-numbers rows)))

;; The story pictures, 160 by 64.  Many of their tiles are the same, so each is there once, in two tables because one can have only 16 KB;
;; SCENE-TILES has the numbers of those of each picture: first the pictures of scenes.png, and then those that are drawn anew in colour.
(defparameter *scenes* '(courtyard couch feast platform notebook heart convoy sisters peacocks envelope blossoms))
(defun scene (name) (or (position name *scenes* :test #'string=) (error "No picture is called ~S" name)))
(defdata scene-colors (array u8 11 56) (picture-colors *scene-colors*))
(defdata scene-palettes (array u8 11 160) (loop for (nil nil . rows) in *scene-colors* append (palette-numbers rows)))
(defparameter *scene-tiles*
  (let ((numbers (make-hash-table :test #'equal)) (seen nil) (map nil))
    (loop for (name rows) in '(("scenes" 11) ("scenes-color" 6))
          do (dolist (tile (picture-tiles (picture name) 0 0 20 (* 8 rows)))
               (unless (gethash tile numbers) (setf (gethash tile numbers) (hash-table-count numbers)) (push tile seen))
               (push (gethash tile numbers) map)))
    (list (nreverse seen) (nreverse map))))
(defconst +half+ 800)
(defdata scene-art-1 (array u8 +half+ 16) (apply #'append (subseq (first *scene-tiles*) 0 800)))
(defdata scene-art-2 u8 (apply #'append (subseq (first *scene-tiles*) 800)))
(defdata scene-tiles (array u16 17 160) (second *scene-tiles*))
(defdata scene-redrawn u8                       ; the row of a picture in SCENE-TILES when it is in colour
  (loop for name in *scenes* for i from 0 for new = (position name *redrawn-scenes*) collect (if new (+ 11 new) i)))

;; The title is a whole screen.  Many of its tiles are the same, and what is left is fewer than 256.
(defun whole-screen (image &optional (palettes (make-list 360 :initial-element 0)))
  "The different tiles of IMAGE, the number of the one at each place, and the palette of each."
  (let ((seen nil) (map nil))
    (loop for tile in (picture-tiles image 0 0 20 18) for palette in palettes for key = (cons palette tile)
          do (unless (member key seen :test #'equal) (setq seen (append seen (list key))))
             (push (position key seen :test #'equal) map))
    (assert (<= (length seen) 256))
    (list (mapcar #'cdr seen) (nreverse map) (mapcar #'car seen))))
(defparameter *title* (whole-screen (picture "title")))
(defparameter *title-2* (whole-screen (picture "title-color") (palette-numbers (cddr *title-colors*))))
(defdata title-art-2 u8 (apply #'append (first *title-2*)))
(defdata title-map-2 u8 (second *title-2*))
(defdata title-palettes u8 (third *title-2*))
(defdata title-colors u8 (picture-colors (list *title-colors*)))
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

;; The four palettes of each area, 2 to 5, and the first of the sprites.  A piece of ground has the first of its colours that the area has.
;; Where something stands on the ground, the lightest or the second colour is that of the ground, so it is the same in all of them.
(defparameter *ground-colors*
  '((court   (snow "#FFFFFF" "#B8D4F0" "#7890C0" "#203050") (green "#FFFFFF" "#A8D0A8" "#388048" "#103020")
             (brick "#F8E8A8" "#D8A080" "#A84838" "#301018") (blue "#FFFFFF" "#90C0E0" "#3868B0" "#101828") (snowy))
    (street  (snow "#FFFFFF" "#B8D4F0" "#7890C0" "#203050") (green "#FFFFFF" "#A8D0A8" "#388048" "#103020")
             (brick "#F8E8A8" "#D8A080" "#A84838" "#301018") (tar "#F8E878" "#A0A0A8" "#606070" "#181820") (snowy))
    (country (snow "#FFFFFF" "#B8D4F0" "#7890C0" "#203050") (green "#FFFFFF" "#A8D0A8" "#388048" "#103020")
             (brick "#F8E8A8" "#D8A080" "#A84838" "#301018") (stone "#FFFFFF" "#D0C0A0" "#887860" "#282018") (snowy))
    (shops   (floor "#FFF8E8" "#D8D0C0" "#989088" "#302820") (green "#FFF8E8" "#F8D040" "#309048" "#103018")
             (wood "#FFF8E8" "#E8B060" "#A85828" "#301810") (blue "#FFF8E8" "#98D0F0" "#4080C0" "#102840") (snowy))
    (home    (floor "#FFF8E8" "#E8D0A8" "#A88868" "#302018") (green "#FFF8E8" "#F8D040" "#309048" "#103018")
             (wood "#FFF8E8" "#E0A860" "#985028" "#301810") (blue "#FFF8E8" "#A0C8E8" "#4070B8" "#182040") (snowy))
    (drains  (concrete "#E0E8D8" "#A0A898" "#606858" "#141C14") (moss "#D0E0A0" "#80A068" "#486840" "#101C10")
             (metal "#F8F0C0" "#E8A840" "#A05020" "#201008") (water "#C0F0F0" "#58B0C0" "#207088" "#082838") (snowy))
    (data    (light "#D8F8F0" "#88D0C0" "#308878" "#083028") (code "#A0FFC0" "#40D080" "#208050" "#041810")
             (metal "#F8F0C0" "#E8A840" "#B04828" "#201008") (deep "#D0E0FF" "#7078E8" "#3838A0" "#080820") (snowy))
    (rest-home (floor "#F8F0E8" "#E0B0B0" "#A06070" "#301820") (green "#F8F0E8" "#A8D0B0" "#508868" "#102820")
             (wood "#F8F0E8" "#E0A860" "#985028" "#301810") (metal "#F8F0E8" "#A8C0D8" "#5078A8" "#182038") (snowy))
    (basin   (walk "#FFFFFF" "#D8C8A8" "#A89070" "#403028") (green "#FFC8DC" "#98C868" "#508838" "#203818")
             (cherry "#FFD0E4" "#98C868" "#885838" "#382018") (water "#FFFFFF" "#A0D0F0" "#4888D0" "#183868")
             (petals "#FFFFFF" "#FFB0D0" "#E070A0" "#702048"))
    ;; and Halpine Court on the night of the story's beginning
    (night   (snow "#B8C8F0" "#8098D8" "#4860A8" "#101838") (green "#B8C8F0" "#6890A8" "#205060" "#081828")
             (brick "#F8E080" "#7868A0" "#583860" "#180C28") (blue "#B8C8F0" "#6888C8" "#304890" "#0C1028")
             (snowy "#FFFFFF" "#E0E8FF" "#7080D0" "#101840"))))
(defparameter *piece-colors*
  '((pine green) (brick brick) (window brick) (roof (snow snow brick brick)) (door brick) (board wood snow) (holly green) (car-l blue stone)
    (car-r blue stone) (street tar) (line tar) (manhole tar) (library scarlet) (glass snow) (awning brick) (arch tar) (gate tar) (hedge green)
    (lamp stone) (fig stone) (stone stone) (wall floor) (wall-window blue green) (books (wood blue wood blue)) (couch-l blue) (couch-r blue)
    (table wood) (stove floor) (fridge blue) (bed blue metal) (radiator floor) (logbook blue) (tree green) (rug scarlet) (shelf wood) (fishcase blue)
    (stairs wood) (indoor-door wood) (mat wood) (drainwall moss) (water water) (lock metal) (shutter metal) (switch metal) (switch-on metal)
    (data-wall code) (void deep) (table-row deep) (port deep) (chair wood) (plant green) (clock wood) (cart metal) (grass green) (petals green)
    (basin water) (cherry-1 cherry) (cherry-2 cherry) (cherry-3 cherry) (cherry-4 cherry))
  "The colours of the pieces of ground: a list is for its four tiles.  What isn't here has the first of its area.")

(defun ground-palettes (area name)
  "The numbers of the palettes of the four tiles of the ground NAME."
  (let ((there (cdr (assoc area *ground-colors*))) (wanted (cdr (assoc name *piece-colors*))))
    (flet ((number (color) (if (eq color 'scarlet) 1 (let ((n (position color there :key #'first))) (and n (< n 4) (+ n 2))))))
      (if (consp (car wanted))
          (mapcar (lambda (c) (or (number c) 2)) (car wanted))
          (make-list 4 :initial-element (or (some #'number wanted) 2))))))

(defdata area-colors (array u8 10 40)
  (loop for (nil . palettes) in *ground-colors*
        append (loop for (name . colors) in palettes append (apply #'color-bytes (or colors (cdr (assoc name *sprite-colors*)))))))

(defparameter *area-tables*
  ;; for each area its tiles, each once in each palette, the four tiles of each piece of ground, and the palettes of the tiles
  (let ((image (picture "tiles")))
    (loop for area in *areas*
          collect (let ((tiles nil) (pieces nil))
                    (assert (<= (length (cdddr area)) 20))
                    (loop for (nil name) in (cdddr area)
                          do (let ((n (or (position name *ground-names*) (error "No ground is called ~S" name)))
                                   (palettes (ground-palettes (first area) name)))
                               (loop for tile in (picture-tiles image (* 16 (mod n 16)) (* 16 (floor n 16)) 2 2)
                                     for key = (cons tile (pop palettes))
                                     do (unless (member key tiles :test #'equal) (setq tiles (append tiles (list key))))
                                        (push (+ 192 (position key tiles :test #'equal)) pieces))))
                    (when (> (length tiles) 64) (error "The area ~A needs ~D tiles and can have 64" (first area) (length tiles)))
                    (list (mapcar #'car tiles) (nreverse pieces) (mapcar #'cdr tiles))))))

(defun filled (list n &optional (with 0)) (append list (make-list (- n (length list)) :initial-element with)))

(defdata area-art (array u8 +areas+ 1024) (loop for (tiles) in *area-tables* append (filled (apply #'append tiles) 1024)))
(defdata area-piece (array u8 +areas+ 80) (loop for (nil pieces) in *area-tables* append (filled pieces 80)))
(defdata area-palettes (array u8 +areas+ 64) (loop for (nil nil palettes) in *area-tables* append (filled palettes 64)))
(defdata area-kind (array u8 +areas+ +pieces+)
  (loop for area in *areas* append (filled (loop for (nil nil kind) in (cdddr area) collect (position kind *kinds*)) 20)))
(defdata area-song u8 (mapcar #'third *areas*))

(load (concatenate 'string *pictures* "story.lisp"))
(load (concatenate 'string *pictures* "places.lisp"))
(load (concatenate 'string *pictures* "music.lisp"))
(load (concatenate 'string *pictures* "engine.lisp"))
