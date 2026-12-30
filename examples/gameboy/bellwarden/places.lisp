;;;; places.lisp -- the thirteen battlefields, their ground, and the pictures behind the talk and the fights.
;;;;
;;;; A battlefield is 16 cells wide and drawn as letters.  From them the whole field is painted, 256 pixels wide, each cell looking at its
;;;; neighbors for its edges, and only then cut into tiles; equal tiles are kept once.  So a field may have 128 different tiles.

(in-package :gb-user)

;;; ---- kinds of ground -----------------------------------------------------------------------------------------------------------------------------

(defparameter *grounds*
  ;; letter, name, what it costs to enter for feet, heavy armor, riders and what floats or flies (99 is never), defense, avoid, health each turn
  '((#\. "Open"     (1 1 1 1)  0 0 0)
    (#\: "Road"     (1 1 1 1)  0 0 0)
    (#\T "Wood"     (2 2 3 1)  1 20 0)
    (#\^ "Crag"     (3 4 99 1) 2 30 0)
    (#\~ "Water"    (99 99 99 1) 0 10 0)
    (#\= "Bridge"   (1 1 1 1)  0 0 0)
    (#\H "Cottage"  (1 1 1 1)  1 10 0)
    (#\F "Shrine"   (1 1 2 1)  2 20 4)
    (#\r "Rubble"   (2 2 3 1)  1 10 0)
    (#\m "The Hush" (2 2 2 1)  0 20 -3)
    (#\_ "Floor"    (1 1 1 1)  0 0 0)
    (#\W "Wall"     (99 99 99 99) 0 0 0)
    (#\P "Pillar"   (99 99 99 99) 0 0 0)
    (#\L "Melt"     (99 99 99 1) 0 0 0)
    (#\* "Landing"  (1 1 1 1)  0 0 0)
    (#\D "Dais"     (1 1 1 1)  2 10 0)
    (#\i "Drifts"   (2 3 3 1)  0 0 0)
    (#\w "Wheat"    (1 2 1 1)  0 15 0)
    (#\s "Shallows" (2 3 2 1)  0 0 0)
    (#\| "Stakes"   (99 99 99 1) 0 0 0)
    (#\! "Beacon"   (1 1 1 1)  1 10 0)
    (#\C "The door" (1 1 1 1)  1 0 0)))
(defun ground-number (letter) (or (position letter *grounds* :key #'first) (error "No ground is written ~S" letter)))
(defgbmacro ground-named (letter) (ground-number letter))
(deftexts ground-names . #.(append (mapcar #'second *grounds*) '("Chime")))
(defconst +grounds+ (length *grounds*))
(defdata ground-cost (array u8 5 +grounds+) (loop for class in '(0 1 2 3 3) append (mapcar (lambda (g) (nth class (third g))) *grounds*)) :near t)
(defdata ground-defense u8 (mapcar #'fourth *grounds*) :near t)
(defdata ground-avoid u8 (mapcar #'fifth *grounds*) :near t)
(defdata ground-health u8 (mapcar (lambda (g) (mod (sixth g) 256)) *grounds*) :near t)

;;; ---- the fields ----------------------------------------------------------------------------------------------------------------------------------

(defparameter *fields*
  '(;; 1: the village of Low Anwick, at dusk
    (dusk
     "TTT^^TTT~~TT.TTT"
     "T..T.....~~..T.T"
     "T.H......~~....T"
     "..:::::..~~.H..."
     "......:..~~.:..."
     "::::::::::==::::"
     "..T...:..~~.:..."
     ".TT.F.:..~~.:.T."
     "......:.~~..:..."
     ".H::::::~~.T:.TT"
     "...T..:.~~..:..T"
     "T.....:..~~.:..."
     "TT..T.:..~~T:TT."
     "TTT.::::::==:TTT")
    ;; 2: the ferry road along the Marl
    (river
     "TT.^^^~~~~~~~~~~"
     "T....^~~~~~~~~~~"
     "..H...~~~~.**~~~"
     "..:...~~~..::..~"
     "..:::..~~T.::.T~"
     "T...:..~~..:F..~"
     "TT..:..~~..:..T~"
     "T...::::===::..~"
     "..T....~~..:.~~~"
     ".TT.F..~~.T:.~~~"
     "..T....~~~~=~~~~"
     ".......~~~~=~~T."
     "::::::..~~.::..T"
     "..^..:...T..::.."
     ".^^^.:::::::::.H"
     "^^^^..T..T..T...")
    ;; 3: the salt strand
    (strand
     "^^^TT...^^^^TT^^"
     "^T......!...T..^"
     "T..H:::::::...TT"
     "...:..ss..:..T.."
     "..r:.ssss.::...."
     "...:ss~~ss.:.^.."
     ".T.:s~~~~s.:.^^."
     "...::====ss:::.."
     "^...ss~~~~s..::."
     "^^.ss~~~~ss...:."
     ".!..s~~~s..r..:."
     "....ss~ss.....!."
     "..:::==:::.T..:."
     "T.:..ss..:::::::"
     "..:.ss~s...T..T."
     "T.:..s~~s.T..TTT")
    ;; 4: the Staghorn wood
    (wood
     "TTTTTTT^^TTTTTTT"
     "TT...TT..TT...TT"
     "T..F..T..T..r..T"
     "TT....:::::...TT"
     "T.TT..:TT.:.TT.T"
     "T..T..:TT.:.T..T"
     "~~..:::..T:::.TT"
     "~~~.:TT..T.T::.T"
     "T~~.:.T....T.:.T"
     "TT~~=~~~.TT..:TT"
     "TT..:.T~~~~~~=~~"
     "T.T.:..T..T..:.T"
     "T...:.TT.H...:.T"
     "TT..::::::::::TT"
     "TTT....TT....TTT"
     "TTTTT.TTTT.TTTTT")
    ;; 5: the stockade at Hob's Cross
    (stockade
     "TTTTTTT..TTTTTTT"
     "T||||||::||||||T"
     "T|r..|.::.|..H|T"
     "T|...|.::.|..:|T"
     "T|.........:::|T"
     "T||.||.::.|.|||T"
     "T|...r.::....r|T"
     "..:::::::::::..."
     "T|..r..::..r..|T"
     "T|.|||.::.|||.|T"
     "T|.|.......|..|T"
     "T|...r.::.r...|T"
     "T||||||::||||||T"
     "TT..T..::..T..TT"
     "T....::::....F.T"
     ".T.T..::..T..TT.")
    ;; 6: the foundry at Kell
    (foundry
     "WWWWWWW__WWWWWWW"
     "W____WW__WW____W"
     "W_LL________LL_W"
     "W_LL__P__P__LL_W"
     "W______________W"
     "WWW__r____r__WWW"
     "W__________L___W"
     "__P__WDDDW_L_P__"
     "_____WDDDW_L____"
     "__P____________W"
     "W_____r__r_____W"
     "WW__P______P__WW"
     "W___L__FF__L___W"
     "W___L______L___W"
     "WWWWWWW__WWWWWWW")
    ;; 7, by the high road: the Cold Stair
    (pass
     "^^^^^^.**.^^^^^^"
     "^^ii...::...ii^^"
     "^i..^..::.^..i.^"
     "^..^^^.:.^^^...^"
     "^.T.^..:..^.T..^"
     "^....ii:ii.....^"
     "^^.i...:...i.^^^"
     "^T..^^^:^^^.:T^^"
     "~~~~~~~=~~~~=~~~"
     "^T..i..:....:.T^"
     "^...i.H:..i.:..^"
     "^^.^^..::...:.^^"
     "^i.^^^..:^^.:i.^"
     "^i....i.::::...^"
     "^^T.F....:..T.^^"
     "^^^T...::...^^^^")
    ;; 7, by the low road: Sarn, in the mist
    (sarn
     "TTTWWWWWWWWWWTTT"
     "TT.W.F..C.F.W.TT"
     "T..W........W..T"
     "T..WWW.::.WWW..T"
     ".H.....::.....H."
     "...mm..::..mm..."
     "..mmm..::..mmm.."
     "::::::::::::::::"
     "..H..:.mm.:..H.."
     "T....:.mm.:....T"
     "TT.r.:....:.r.TT"
     "~~mm.::::::.mm~~"
     "~mmmm..::..mmmm~"
     "~~mm..m::m..mm~~"
     "T~~..mm::mm..~~T"
     "TT~~..m::m..~~TT")
    ;; 8: the drowned abbey
    (abbey
     "~~~WWWWWWWWWW~~~"
     "~~~W__D__D__W~~~"
     "~~~W_P____P_W~~~"
     "~mmW________W~~~"
     "~m.r_P____P_r.m~"
     "~..WWW____WWW..~"
     "~F..mm:__:mm...~"
     "~~..mm.::.mm..~~"
     "~~~..~~::~~..~~~"
     "~~~mm~~==~~mm~~~"
     "~~..m..::..m..~~"
     "~T.r...::...r.T~"
     "~T..mm.::.mm..T~"
     "~~.F...::...F.~~"
     "~~~~...::...~~~~")
    ;; 9: the wheat at Harrow
    (harrow
     "TT..:......:..TT"
     "T.H.:.wwww.:.H.T"
     "...::.wwww.::..."
     ".wwww::::::wwww."
     ".wwww.:..:.wwww."
     ".wwww.:.F:.wwww."
     "...^..:..:..^..."
     "~~s~~~=~~=~~~s~~"
     "..s...:..:...s.."
     ".wwww.:..:.wwww."
     ".wwww::::::wwww."
     ".wwww..::..wwww."
     "....T..::..T...."
     ".ww....::....ww."
     "Tww.H..::..T.wwT"
     "TTT....::....TTT")
    ;; 10: the walls, at night
    (walls
     "WWWW__D**D__WWWW"
     "WW____::::____WW"
     "W__P___::___P__W"
     "W______::______W"
     "WrWWWW_::_WWWWrW"
     "WrWWWW_::_WWWWrW"
     "~=~~~W_::_W~~~=~"
     "~=~~~~~==~~~~~=~"
     "~=~~~~~==~~~~~=~"
     ".:.....::.....:."
     ".:Tr...::...rT:."
     ".::::::::::::::."
     "TT...r.::.r...TT"
     "T..H...::..F...T"
     "TT...T.::.T...TT"
     "TTT....::....TTT")
    ;; 11: under the palace
    (undercroft
     "WWWWWWWWWWWWWWWW"
     "W!__W__FF__W__!W"
     "W___W_P__P_W___W"
     "WW_WW______WW_WW"
     "W______mm______W"
     "W_P__P_mm_P__P_W"
     "W____WWWWWW____W"
     "W_~~_W____W_~~_W"
     "W_~~___DD___~~_W"
     "W____W____W____W"
     "W_P__WW__WW__P_W"
     "W______________W"
     "WW_WWW_PP_WWW_WW"
     "W___W______W___W"
     "W!__W______W__!W"
     "WWWWWWW__WWWWWWW")
    ;; 12: the hall under the Great Bell
    (hall
     "WWWWWWWWWWWWWWWW"
     "WWW___DDDD___WWW"
     "WW____DDDD____WW"
     "W___P______P___W"
     "W______________W"
     "W_WW__P__P__WW_W"
     "W_WF________FW_W"
     "W______________W"
     "W__P___mm___P__W"
     "WWWW__mmmm__WWWW"
     "W______mm______W"
     "W__P________P__W"
     "W____r____r____W"
     "WW_____FF_____WW"
     "WWW__________WWW"
     "WWWWWW____WWWWWW")))
(defconst +fields+ (length *fields*))
(defdata field-rows u8 (mapcar (lambda (f) (length (cdr f))) *fields*) :near t)
(dolist (f *fields*) (dolist (row (cdr f)) (unless (= (length row) 16) (error "A row of ~S is not 16 cells: ~S" (car f) row))))
(defun cell (rows x y)
  (if (and (< -1 x 16) (< -1 y (length rows))) (char (nth y rows) x) nil))
(defdata field-ground (array u8 +fields+ 256)
  (loop for (nil . rows) in *fields* append (loop for y below 16 append (loop for x below 16 collect (ground-number (or (cell rows x y) #\W))))))

;;; ---- painting them -------------------------------------------------------------------------------------------------------------------------------

(defparameter *field-themes*
  ;; grass light and dark, leaves light and dark, road light and dark, water light and dark, stone light, middle and dark, roof, ink
  '((dusk    #x90B860 #x709848 #x589048 #x305838 #xD8B880 #xB08C58 #x78A8D0 #x4878B0 #xC8C0B0 #x908880 #x585060 #xC86048 #x282038)
    (river   #xA8D068 #x80B050 #x509848 #x286040 #xE8D098 #xC0A068 #x70C0E8 #x3888C8 #xD0C8B8 #x989088 #x606068 #xD07040 #x202840)
    (strand  #xF0E0B0 #xD8C088 #x90A850 #x486838 #xD0A870 #xA88050 #x78D8D8 #x3090B0 #xD8D0C0 #xA09080 #x686060 #xB85048 #x283040)
    (wood    #x78A858 #x588840 #x3C7840 #x1C4830 #xB89868 #x886840 #x5890A8 #x306880 #xB8B8A0 #x808870 #x485048 #x985038 #x141C20)
    (stockade #xC8A860 #xA88848 #xC87830 #x783820 #xD8C090 #xA88058 #x7098A8 #x406880 #xC8B090 #x987858 #x583828 #xA84038 #x281818)
    (foundry #xA89080 #x887068 #x589048 #x305838 #xB8A090 #x987C70 #xF8D048 #xF07020 #xA08880 #x705860 #x443848 #xC86048 #x201828)
    (pass    #xE8F0F8 #xB8CCE0 #x588878 #x284850 #xC0C0C8 #x9098A8 #x587890 #x305068 #xC8D0E0 #x8898B0 #x485870 #xA04850 #x182038)
    (sarn    #x9890A0 #x787088 #x586070 #x302840 #xB8A8A8 #x908088 #x485070 #x303858 #xE0D8E8 #x907898 #x483858 #x784868 #x181428)
    (abbey   #x90A898 #x708C80 #x587868 #x304840 #xB0B0A0 #x888C88 #x486878 #x304C60 #xC0C8C8 #x889498 #x505C68 #x587868 #x182028)
    (harrow  #xC8C860 #xA0A848 #x88A040 #x486028 #xE0C890 #xB89058 #x68B0D8 #x3878B0 #xD8C8A8 #xA89070 #x685848 #xC05838 #x302018)
    (walls   #x586888 #x405070 #x305868 #x182840 #x8890A8 #x606888 #x304880 #x182858 #x9098B8 #x606888 #x303858 #xC09040 #x080C20)
    (undercroft #x809088 #x607068 #x486858 #x283830 #x98A898 #x708078 #x306070 #x184050 #xB0C8B8 #x688078 #x304040 #x508870 #x081418)
    (hall    #xB8A8C0 #x9888A8 #x587868 #x304840 #xD0B8D0 #xA088B0 #x486878 #x304C60 #xC8B8D8 #x807098 #x483C60 #xB83850 #x1C1430)))
(defparameter *field-theme* nil)
(defun shade (n) (nth n (cdr *field-theme*)))
(defun indoors-p () (member (car *field-theme*) '(foundry hall undercroft) :test #'same))
(defun same (a b) (string= (string a) (string b)))

(defun paint-plain (x y n)
  (if (indoors-p)
      (paint-floor x y)
      (progn (box (shade 0) x y 16 16)
             (case (mod n 3)
               (0 (stamp (+ x 3) (+ y 4) (list #\# (shade 1)) "#..#" ".##." ) (stamp (+ x 10) (+ y 11) (list #\# (shade 1)) "#.#" ".#."))
               (1 (stamp (+ x 10) (+ y 3) (list #\# (shade 1)) "#.#" ".#."))
               (t (stamp (+ x 2) (+ y 11) (list #\# (shade 1)) "#..#" ".##."))))))
(defun paint-floor (x y)
  (box (shade 0) x y 16 16)
  (box (shade 1) x (+ y 7) 16 1) (box (shade 1) x (+ y 15) 16 1) (box (shade 1) (+ x 7) y 1 8) (box (shade 1) (+ x 15) (+ y 8) 1 8))
(defun paint-edges (x y rows cx cy inside color &optional (deep 2))
  "An uneven edge of COLOR on the sides where the neighbor is not one of the letters INSIDE."
  (flet ((out-p (dx dy) (let ((c (cell rows (+ cx dx) (+ cy dy)))) (and c (not (find c inside))))))
    (dotimes (i 16)
      (let ((d (if (member (mod i 8) '(2 3 6)) (1+ deep) deep)))
        (when (out-p 0 -1) (box color (+ x i) y 1 d)) (when (out-p 0 1) (box color (+ x i) (+ y (- 16 d)) 1 d))
        (when (out-p -1 0) (box color x (+ y i) d 1)) (when (out-p 1 0) (box color (+ x (- 16 d)) (+ y i) d 1))))))
(defun paint-tree (x y)
  (let ((ink (shade 12)) (dark (shade 3)) (light (shade 2)))
    (oval ink (+ x 7.5) (+ y 13) 5 2) (box ink (+ x 6) (+ y 11) 4 4)
    (oval ink (+ x 7.5) (+ y 6.5) 7.4 6.6) (oval dark (+ x 7.5) (+ y 6.5) 6.4 5.6) (oval light (+ x 6.5) (+ y 5) 4.6 3.6)
    (stamp (+ x 4) (+ y 3) (list #\# (shade 0)) ".##" "#.." ) (stamp (+ x 8) (+ y 7) (list #\# dark) "#.#" ".#.") (stamp (+ x 3) (+ y 9) (list #\# light) "#..#" ".##.")))
(defun paint-water (x y n)
  (box (shade 7) x y 16 16)
  (if (evenp n)
      (progn (box (shade 6) (+ x 2) (+ y 4) 4 1) (box (shade 6) (+ x 6) (+ y 5) 2 1) (box (shade 6) (+ x 10) (+ y 11) 4 1) (box (shade 6) (+ x 8) (+ y 12) 2 1))
      (progn (box (shade 6) (+ x 9) (+ y 3) 4 1) (box (shade 6) (+ x 1) (+ y 10) 4 1) (box (shade 6) (+ x 5) (+ y 11) 2 1))))
(defun paint-wall (x y rows cx cy)
  (let ((below (cell rows cx (1+ cy))))
    (if (or (null below) (char= below #\W))
        (progn (box (shade 10) x y 16 16) (box (shade 12) x (+ y 7) 16 1) (box (shade 12) (+ x 7) y 1 7) (box (shade 12) (+ x 15) (+ y 8) 1 8) (box (shade 12) x (+ y 15) 16 1))
        (progn (box (shade 10) x y 16 5) (box (shade 8) x (+ y 5) 16 1) (box (shade 9) x (+ y 6) 16 9)
               (box (shade 10) x (+ y 10) 16 1) (box (shade 10) (+ x 4) (+ y 6) 1 4) (box (shade 10) (+ x 12) (+ y 6) 1 4) (box (shade 10) (+ x 8) (+ y 11) 1 4)
               (box (shade 12) x (+ y 15) 16 1)))))
(defun paint-switch (x y lit)
  "What the beacons of the strand and the chimes under the palace look like, before and after."
  (let ((ink (shade 12)))
    (if (indoors-p)
        (progn (paint-floor x y)
               (box ink (+ x 1) (+ y 1) 14 2) (box ink (+ x 1) (+ y 1) 2 14) (box ink (+ x 13) (+ y 1) 2 14)
               (oval ink (+ x 7.5) (+ y 8) 4.6 5) (oval (if lit #xF8E080 (shade 9)) (+ x 7.5) (+ y 7.5) 3.6 3.6) (box ink (+ x 3) (+ y 11) 10 2) (box (if lit #xF8E080 (shade 9)) (+ x 4) (+ y 10) 8 1))
        (progn (paint-plain x y 1)
               (poly ink (+ x 1) (+ y 15) (+ x 4) (+ y 8) (+ x 11) (+ y 8) (+ x 14) (+ y 15)) (poly (shade 9) (+ x 3) (+ y 14) (+ x 5) (+ y 9) (+ x 10) (+ y 9) (+ x 12) (+ y 14)) (box ink (+ x 2) (+ y 7) 12 2)
               (if lit
                   (progn (poly #xB83020 (+ x 2) (+ y 7) (+ x 4) (+ y 2) (+ x 7) (- y 1) (+ x 11) (+ y 3) (+ x 13) (+ y 7)) (poly #xF8D048 (+ x 5) (+ y 7) (+ x 7) (+ y 2) (+ x 10) (+ y 7)))
                   (progn (line (shade 11) (+ x 3) (+ y 6) (+ x 11) (+ y 3) 2) (line (shade 11) (+ x 4) (+ y 3) (+ x 11) (+ y 6) 2)))))))
(defun paint-cell (rows cx cy)
  (let* ((x (* 16 cx)) (y (* 16 cy)) (c (cell rows cx cy)) (n (+ (* 5 cx) (* 7 cy))) (ink (shade 12)))
    (case c
      (#\. (paint-plain x y n))
      ((#\:) (box (shade 4) x y 16 16)
       (stamp (+ x 4) (+ y 5) (list #\# (shade 5)) "##....#" "......." "...##..")
       (paint-edges x y rows cx cy ":=H*F_!D" (shade 0)))
      (#\T (paint-plain x y 1) (paint-tree x y))
      (#\^ (paint-plain x y 1)
       (poly ink (- x 1) (+ y 15) (+ x 7) (+ y 0) (+ x 16) (+ y 15)) (poly (shade 9) (+ x 1) (+ y 14) (+ x 7) (+ y 2) (+ x 14) (+ y 14))
       (poly (shade 8) (+ x 2) (+ y 13) (+ x 7) (+ y 2) (+ x 7) (+ y 13)) (line ink (+ x 8) (+ y 6) (+ x 10) (+ y 13)))
      (#\~ (paint-water x y (+ cx cy)) (unless (same (car *field-theme*) 'foundry) (paint-edges x y rows cx cy "~=*WLs^" (shade 6) 1)))
      (#\= (let ((across (not (and (find (or (cell rows cx (1- cy)) #\~) ":=*r") (find (or (cell rows cx (1+ cy)) #\~) ":=*r")))))
             (box (shade 5) x y 16 16)
             (if across
                 (progn (loop for i from 0 below 16 by 4 do (box ink (+ x i 3) y 1 16)) (box ink x y 16 1) (box (shade 4) x (+ y 1) 16 2) (box ink x (+ y 3) 16 1) (box ink x (+ y 12) 16 1) (box (shade 4) x (+ y 13) 16 2) (box ink x (+ y 15) 16 1))
                 (progn (loop for i from 0 below 16 by 4 do (box ink x (+ y i 3) 16 1)) (box ink x y 1 16) (box (shade 4) (+ x 1) y 2 16) (box ink (+ x 3) y 1 16) (box ink (+ x 12) y 1 16) (box (shade 4) (+ x 13) y 2 16) (box ink (+ x 15) y 1 16)))))
      (#\H (paint-plain x y 1)
       (box ink (+ x 1) (+ y 6) 14 10) (box (shade 8) (+ x 2) (+ y 8) 12 7)
       (poly ink (- x 1) (+ y 8) (+ x 4) (+ y 0) (+ x 11) (+ y 0) (+ x 16) (+ y 8)) (poly (shade 11) (+ x 1) (+ y 7) (+ x 4) (+ y 1) (+ x 11) (+ y 1) (+ x 14) (+ y 7))
       (box ink (+ x 6) (+ y 10) 5 6) (box (shade 11) (+ x 7) (+ y 11) 3 5) (box ink (+ x 3) (+ y 10) 2 2) (box ink (+ x 12) (+ y 10) 1 2))
      (#\F (paint-plain x y 1)
       (box ink (+ x 1) (+ y 13) 14 3) (box (shade 8) (+ x 2) (+ y 14) 12 1) (box ink (+ x 2) (+ y 3) 4 11) (box ink (+ x 10) (+ y 3) 4 11) (box (shade 8) (+ x 3) (+ y 4) 2 9) (box (shade 8) (+ x 11) (+ y 4) 2 9)
       (box ink (+ x 1) (+ y 0) 14 5) (box (shade 8) (+ x 2) (+ y 1) 12 3) (box (shade 9) (+ x 2) (+ y 3) 12 1)
       (box ink (+ x 6) (+ y 5) 4 6) (box (shade 5) (+ x 7) (+ y 5) 2 5) (box ink (+ x 5) (+ y 10) 6 1))
      (#\r (paint-plain x y 1)
       (loop for (a b w h) in '((1 8 6 6) (8 4 6 5) (9 11 5 4)) do (box ink (+ x a) (+ y b) w h) (box (shade 9) (+ x a 1) (+ y b 1) (- w 2) (- h 2)) (box (shade 8) (+ x a 1) (+ y b 1) (- w 2) 1)))
      (#\m (paint-plain x y 1)
       (loop for j below 16 do (loop for i below 16 do (when (dithered-p i j (+ 6 (* 3 (sin (+ (/ i 2.546) (/ j 2.546)))))) (ink-dot (+ x i) (+ y j) (shade 8)))))
       (loop for (a b w) in '((1 3 7) (6 8 8) (2 13 8)) do (box (shade 8) (+ x a) (+ y b) w 2)))
      (#\_ (paint-floor x y))
      (#\D (box (shade 11) x y 16 16) (box (shade 10) x (+ y 15) 16 1) (box (shade 10) (+ x 15) y 1 16) (stamp (+ x 5) (+ y 5) (list #\# (shade 10)) "..#.." ".#.#." "#...#" ".#.#." "..#.."))
      (#\W (paint-wall x y rows cx cy))
      (#\P (paint-floor x y) (oval ink (+ x 7.5) (+ y 13) 7 2.6) (box ink (+ x 3) (+ y 1) 10 13) (box (shade 9) (+ x 4) (+ y 2) 8 11) (box (shade 8) (+ x 5) (+ y 2) 3 11)
       (box ink (+ x 2) (+ y 0) 12 4) (box (shade 8) (+ x 3) (+ y 1) 10 2) (oval (shade 9) (+ x 7.5) (+ y 13) 5.4 1.4))
      (#\L (box (shade 7) x y 16 16) (stamp (+ x 2) (+ y 3) (list #\# (shade 6)) "####......" ".#####...." "......###." ".........." "...###...." "..#####.##" "...##..###") (paint-edges x y rows cx cy "L" (shade 12) 1))
      (#\* (box (shade 5) x y 16 16) (loop for i from 3 below 16 by 4 do (box ink x (+ y i) 16 1)) (box ink (+ x 7) (+ y 1) 1 12) (poly (shade 11) (+ x 8) (+ y 1) (+ x 14) (+ y 4) (+ x 8) (+ y 7)))
      (#\i (box (shade 1) x y 16 16) (loop for (a b w) in '((1 4 6) (8 9 7) (2 13 5)) do (oval (shade 8) (+ x a (/ w 2)) (+ y b 1) (/ w 2) 1.6) (oval #xFFFFFF (+ x a (/ w 2)) (+ y b) (/ w 2) 1.4)))
      (#\w (box (shade 1) x y 16 16)
       (loop for j from 0 below 16 by 8 do (loop for i from 0 below 16 by 4 do (box #x906820 (+ x i 1) (+ y j 3) 1 5) (box #xF0D060 (+ x i 1) (+ y j) 1 4) (box #xF0D060 (+ x i) (+ y j 1) 1 2) (box #xF0D060 (+ x i 2) (+ y j 1) 1 2))))
      (#\s (box (shade 6) x y 16 16) (stamp (+ x 2) (+ y 3) (list #\# (shade 0)) "###......." ".....###.." ".........." ".........." "..####...." ".........." ".......###" "####......"))
      (#\| (paint-plain x y 1)
       (loop for i from 0 below 16 by 4 do (box ink (+ x i) (+ y 1) 4 14) (box (shade 4) (+ x i 1) (+ y 2) 1 12) (box (shade 5) (+ x i 2) (+ y 2) 1 12) (box (shade 0) (+ x i) (+ y 1) 1 1) (box (shade 0) (+ x i 3) (+ y 1) 1 1))
       (box ink x (+ y 9) 16 1) (box (shade 10) x (+ y 7) 16 2) (box ink x (+ y 15) 16 1))
      (#\! (paint-switch x y nil))
      (#\C (box ink x y 16 16) (oval (shade 8) (+ x 7.5) (+ y 7) 6.4 6.4) (box (shade 8) (+ x 1) (+ y 7) 13 9) (oval (shade 11) (+ x 7.5) (+ y 7.5) 5 5.4) (box (shade 11) (+ x 3) (+ y 7) 10 9) (box ink (+ x 7) (+ y 3) 2 13) (ink-dot (+ x 5) (+ y 10) #xF0D060) (ink-dot (+ x 10) (+ y 10) #xF0D060))
      (t (error "No picture for ~S" c)))))

(defun ground-first (palette)
  "The open ground is color 0 wherever it is, so that it has one shade when it is shown in blues or reds."
  (if (member (shade 0) palette) (cons (shade 0) (let ((rest (remove (shade 0) palette))) (append rest (loop repeat (- 3 (length rest)) collect (car (last palette)))))) palette))
(defparameter *painted* nil)                    ; for each field: palettes, tiles, metatiles (8 bytes each), the metatile of each cell
(defun paint-field (field)
  (setq *field-theme* (find (car field) *field-themes* :key #'car :test #'same))
  (new-canvas 256 272 #x000000)
  (let ((rows (cdr field)) (tiles nil) (metas nil) (cells nil) (count 0))
    (dotimes (y (length rows)) (dotimes (x 16) (paint-cell rows x y)))
    (paint-switch 0 256 t)                      ; below the field: it is only seen when somebody has lit one
    (let ((palettes (mapcar #'ground-first (some-palettes (different-heaps (append (when (find #\! (apply #'concatenate 'string rows)) (loop for (dx dy) in '((0 256) (8 256) (0 264) (8 264)) collect (tile-heap dx dy))) (picture-heaps 256 (* 16 (length rows))))) 4)))
          (seen (make-hash-table :test #'equal)))
      (dotimes (cy 17)
        (dotimes (cx 16)
          (let ((meta nil))
            (when (or (< cy (length rows)) (and (= cy 16) (= cx 0) (find #\! (apply #'concatenate 'string rows))))
              (loop for (dx dy) in '((0 0) (8 0) (0 8) (8 8))
                    do (let* ((x (+ (* 16 cx) dx)) (y (+ (* 16 cy) dy)) (p (best-palette (tile-heap x y) palettes)) (bytes (tile-bytes x y (nth p palettes))) (key bytes))
                         (unless (gethash key seen) (setf (gethash key seen) count) (incf count) (push bytes tiles))
                         (setq meta (append meta (list (gethash key seen) (logior 8 (1+ p))))))))
            (unless meta (setq meta (list 0 9 0 9 0 9 0 9)))
            (let ((n (position meta metas :test #'equal))) (unless n (setq n (length metas) metas (append metas (list meta)))) (push n cells)))))
      (when (> count 128) (error "~S has ~D tiles, and there is room for 128" (car field) count))
      (format t "~&~A: ~D tiles, ~D cells~%" (car field) count (length metas))
      (let ((cells (nreverse cells))) (list palettes (nreverse tiles) metas (subseq cells 0 256) *canvas* (nth 256 cells))))))
(setq *painted* (mapcar #'paint-field *fields*))

(defun running (lists) "Where each list begins when they are joined." (let ((n 0)) (loop for l in lists collect n do (incf n (length l)))))
(defun flat (lists) (apply #'append lists))
(defparameter *field-tiles* (mapcar (lambda (f) (flat (second f))) *painted*))
(defparameter *field-metas* (mapcar (lambda (f) (flat (third f))) *painted*))
(defdata field-tiles u8 (flat *field-tiles*)) (defdata field-tiles-at u16 (running *field-tiles*) :near t) (defdata field-tiles-size u16 (mapcar #'length *field-tiles*) :near t)
(defdata field-metas u8 (flat *field-metas*)) (defdata field-metas-at u16 (running *field-metas*) :near t) (defdata field-lit u8 (mapcar #'sixth *painted*)) ; the metatile of a lit beacon
(defdata field-cells (array u8 +fields+ 256) (flat (mapcar #'fourth *painted*)))
(defdata field-colors (array u8 +fields+ 32) (flat (mapcar (lambda (f) (palette-bytes (first f))) *painted*)))

;;; ---- behind a fight: 64 by 24 pixels of horizon that repeat, two by two tiles of ground, and the sky: 29 tiles ------------------------------

(defun paint-strip (theme)
  (setq *field-theme* (find theme *field-themes* :key #'car :test #'same))
  (new-canvas 64 40 (if (indoors-p) (shade 10) (shade 6)))
  (cond ((same theme 'dusk) (oval (shade 3) 14 24 22 12) (oval (shade 3) 52 25 20 9) (oval (shade 1) 34 30 30 12) (box (shade 8) 36 11 9 8) (poly (shade 11) 34 11 40 5 46 11) (box (shade 12) 39 14 3 5))
        ((same theme 'river) (poly (shade 9) 0 22 18 6 34 22) (poly (shade 8) 6 16 18 6 20 12) (poly (shade 9) 28 22 46 9 64 22) (box (shade 7) 0 17 64 7) (loop for x from 2 below 64 by 13 do (box (shade 6) x 19 5 1) (box (shade 6) (+ x 5) 22 4 1)))
        ((same theme 'wood) (box (shade 3) 0 6 64 18) (loop for x from 2 below 64 by 16 do (box (shade 12) (+ x 5) 8 4 16) (oval (shade 2) (+ x 7) 6 9 5)) (box (shade 2) 0 21 64 3))
        ((same theme 'foundry) (box (shade 9) 0 4 64 17) (loop for x from 0 below 64 by 16 do (box (shade 10) x 4 2 17) (box (shade 10) (+ x 4) 10 10 11)) (box (shade 7) 6 13 6 8) (box (shade 6) 7 16 4 5) (box (shade 7) 38 13 6 8) (box (shade 6) 39 16 4 5) (box (shade 12) 0 21 64 3))
        ((same theme 'abbey) (box (shade 9) 0 8 64 14) (loop for x from 4 below 64 by 16 do (oval (shade 10) (+ x 4) 12 4 4) (box (shade 10) x 12 9 10)) (loop for y from 14 below 24 do (dotimes (x 64) (when (dithered-p x y (* 1.6 (- y 13))) (ink-dot x y (shade 8))))))
        ((same theme 'strand) (box (shade 7) 0 15 64 6) (loop for x from 2 below 64 by 13 do (box (shade 0) x 17 5 1) (box (shade 0) (+ x 5) 19 4 1)) (box (shade 0) 0 21 64 3) (oval (shade 8) 14 7 8 3) (oval (shade 8) 22 9 7 2.4) (poly (shade 10) 34 18 40 7 44 12 49 5 54 18))
        ((same theme 'stockade) (oval (shade 2) 10 10 12 8) (oval (shade 2) 34 9 14 7) (oval (shade 2) 56 10 12 8) (loop for x from 0 below 64 by 4 do (box (shade 12) x 9 4 13) (box (shade 5) (+ x 1) 8 2 13)) (box (shade 10) 0 14 64 2) (box (shade 0) 0 22 64 2))
        ((same theme 'pass) (poly (shade 9) 0 24 14 3 30 24) (poly (shade 0) 9 10 14 3 19 10 14 13) (poly (shade 9) 26 24 44 1 64 24) (poly (shade 0) 38 9 44 1 51 9 45 13) (box (shade 0) 0 21 64 3))
        ((same theme 'sarn) (box (shade 9) 0 0 64 24) (loop for (x h) in '((2 8) (18 12) (36 6) (50 11)) do (box (shade 10) x h 11 16) (poly (shade 10) (- x 2) h (+ x 5) (- h 6) (+ x 13) h) (box (shade 8) (+ x 4) (+ h 4) 3 4)) (loop for y from 15 below 24 do (dotimes (x 64) (when (dithered-p x y (* 1.6 (- y 14))) (ink-dot x y (shade 8))))))
        ((same theme 'harrow) (oval (shade 8) 12 6 8 3) (oval (shade 8) 44 10 9 3) (oval (shade 2) 16 24 24 9) (oval (shade 2) 52 24 18 7) (box #xF0D060 0 19 64 5) (loop for x from 0 below 64 by 2 do (box #x906820 x (+ 20 (mod x 4)) 1 3)))
        ((same theme 'walls) (box (shade 7) 0 0 64 24) (loop for (x y) in '((5 2) (18 5) (33 1) (47 4) (52 2)) do (ink-dot x y #xF8F8D0)) (box (shade 9) 0 10 64 14) (loop for x from 0 below 64 by 8 do (box (shade 9) x 7 5 3)) (loop for y from 13 below 24 by 5 for o in '(0 4 0) do (box (shade 10) 0 y 64 1) (loop for x from o below 64 by 8 do (box (shade 10) x y 1 5))))
        ((same theme 'undercroft) (box (shade 10) 0 0 64 24) (loop for x from 0 below 64 by 32 do (oval (shade 9) (+ x 14) 14 11 10) (box (shade 9) (+ x 3) 14 23 7) (oval (shade 12) (+ x 14) 15 8 8) (box (shade 12) (+ x 6) 15 17 6)) (box (shade 7) 0 21 64 3))
        (t (box (shade 9) 0 0 64 21) (loop for x from 0 below 64 by 32 do (box (shade 11) (+ x 8) 0 12 17) (poly (shade 11) (+ x 8) 17 (+ x 20) 17 (+ x 14) 21) (box (shade 8) (+ x 26) 0 4 21)) (box (shade 10) 0 21 64 3)))
  (box (shade 0) 0 24 64 16)
  (if (indoors-p) (paint-floor 0 24) (paint-plain 0 24 0))
  (dotimes (x 64) (ink-dot x 23 (shade 1)))
  *canvas*)
(defun cut (canvas wide high palettes &optional (area nil))
  "The bytes of the tiles of a picture, and the number of the palette of each."
  (setq *canvas* canvas *wide* wide *high* high)
  (let ((bytes nil) (which nil))
    (loop for (x y) in (or area (loop for y from 0 below high by 8 append (loop for x from 0 below wide by 8 collect (list x y))))
          do (let ((n (best-palette (tile-heap x y) palettes))) (push n which) (push (tile-bytes x y (nth n palettes)) bytes)))
    (list (flat (nreverse bytes)) (nreverse which))))
(defparameter *strips*                          ; each has four palettes of its own, which are only there during a fight
  (loop for (theme) in *fields*
        collect (let* ((canvas (paint-strip theme)) (area (append (loop for y in '(0 8 16) append (loop for x from 0 below 64 by 8 collect (list x y))) '((0 24) (8 24) (0 32) (8 32))))
                       (palettes (some-palettes (loop for (x y) in area collect (tile-heap x y)) 4)))
                  (append (cut canvas 64 40 palettes area) (list palettes)))))
(defdata strip-colors (array u8 +fields+ 32) (loop for (nil nil palettes) in *strips* append (palette-bytes palettes)))
(defdata strip-tiles (array u8 +fields+ 448) (flat (mapcar #'first *strips*)))
(defdata strip-palettes (array u8 +fields+ 28) (loop for (nil which) in *strips* append (mapcar #'1+ which)))
