;;;; places.lisp -- the rooms of Snow Depth at Twinbrook, who and what is in them, and the tables made of that.
;;;;
;;;; A room is ten pieces of ground wide and eight high; the letters are those of *AREAS*.  After the map:
;;;;   (:exits north south west east)       the rooms beyond the edges, or NIL
;;;;   (:doors (x y room x y [stage])...)   where a door leads, and from which stage of the story on
;;;;   (:things (kind sheet x y what from to [flag])...)   what is there from one stage of the story to another; see *THINGS*.
;;;;       A thing with a flag is gone once the flag is set; one with (flag) is only there afterwards.

(in-package :gb-user)

(defparameter *things*
  '(person look item prize crow drift rat lanyard outlier null raccoon blank van shot)
  "A PERSON talks and is in the way; LOOK is a place to face; an ITEM is picked up; a PRIZE is one that appears when the room is done.
The rest are enemies.")
(defparameter *items* '(ruler bun key flour butter sweater sock ball thermos scone))
(defparameter *flags*
  '(none got-ruler got-flour got-butter got-salmon got-sweater got-ball got-thermos got-sock got-scone key-1 key-2 key-3 key-4 key-5 key-6
    got-bun-1 got-bun-2 got-bun-3 met-loomis)
  "What the game remembers, besides the stage of the story.")
(defmacro define-names (prefix names)
  `(progn ,@(loop for n in (symbol-value names) for i from 0 collect `(defconst ,(intern (format nil "+~A-~A+" prefix n)) ,i))))
(define-names thing *things*)
(define-names item *items*)
(define-names flag *flags*)

(defparameter *rooms*
  '(;; ---- Halpine Court ----
    (yard-w court
     ("==========" "ffFfffffff" "T.%..*...," "T,.%%..%%%" "TH...%%..." "T..*....,T" "T,....*..T" "TTTTTTTTTT")
     (:exits nil nil nil yard)
     (:things (look nil 1 4 find 2 2) (drift drift 5 5 0 1 5) (drift drift 7 3 0 2 5) (crow crow 4 6 0 4 8)))
    (yard court
     ("==========" "ffffffffff" "..,......." "%...B....." "........,." "Trrrrrr..T" "TwWwDWw..T" "T.,..:...T")
     (:exits nil nil yard-w lot)
     (:doors (4 6 hall 4 6))
     (:things (drift drift 7 5 0 5 8) (crow crow 1 2 0 4 8)))
    (lot court
     ("==========" "ffffffffff" ".........T" "...cC....T" "....*....T" "T........T" "T..cC.cC.T" "TTTT..TTTT")
     (:exits nil street-1 yard nil)
     (:things (look nil 3 3 car 0 11) (look nil 4 3 car 0 11) (look nil 3 3 car-go 12 12) (look nil 4 3 car-go 12 12)
              (crow crow 7 2 0 4 8) (lanyard lanyard 7 5 0 9 12)))
    ;; ---- Twinbrook ----
    (street-1 street
     ("TTTT..TTTT" "rrrr..rrrr" "wWwW..WwWw" ".........." "ssssssssss" "----------" "ssssssssss" "bbbbbbbbbb")
     (:exits lot nil corner station)
     (:things (crow crow 1 4 0 1 8) (drift drift 7 5 0 1 8) (lanyard lanyard 2 5 0 9 12) (lanyard lanyard 7 4 0 9 12)))
    (station street
     ("TTTrrrrTTT" "TTTwUwwTTT" "T..*.*...T" ".........T" "sssssssssT" "---------T" "sssssssssT" "bbbbbbbbbT")
     (:exits nil nil street-1 nil)
     (:doors (4 1 pike-1 1 2))
     (:things (drift drift 6 4 0 1 8) (drift drift 3 6 0 1 8) (lanyard lanyard 5 5 0 9 12)))
    (corner street
     ("TTTrrrrTTT" "TTTwWWwTTT" "T...l..B.T" ".........." "ssssssssss" "--m-------" "ssssssssss" "bbbbbbbbbb")
     (:exits nil nil parklawn street-1)
     (:doors (2 5 drain-2 7 6 9))
     (:things (look nil 4 2 library-empty 0 9) (look nil 4 2 library 10 10) (person neighbour 6 3 neighbour 0 9)
              (person neighbour 6 3 neighbour-2 10 12) (crow crow 1 4 0 1 8) (lanyard lanyard 8 5 0 9 9)))
    (parklawn street
     ("rrrrrrrrrr" "WwWwGGwWwW" "T........T" "T........." "Tsssssssss" "T---------" "Tsssssssss" "Tbbbbbbbbb")
     (:exits nil nil nil corner)
     (:things (look nil 4 1 halcyon 0 99) (look nil 5 1 halcyon 0 99) (lanyard lanyard 3 4 0 1 12) (lanyard lanyard 7 3 0 9 12)
              (item i-bun 1 2 bun 0 99 got-bun-1)))
    (pike-1 street
     ("rrrrrrrrrr" "wUwgaDagww" "T........." "T..*......" "Tsssssssss" "T---------" "Tsssssssss" "bbbbbbbbbb")
     (:exits nil nil nil pike-2)
     (:doors (1 1 station 4 2) (5 1 store 4 6))
     (:things (crow crow 8 3 0 1 8) (drift drift 6 5 0 1 8) (lanyard lanyard 6 5 0 9 12)))
    (pike-2 street
     ("rrrrrrrrrr" "wgwaDagwgw" ".........T" "...*.....T" "sssssssssT" "---------T" "sssssssssT" "bbbbbbbbbT")
     (:exits nil nil pike-1 nil)
     (:doors (4 1 shop 4 6))
     (:things (crow crow 7 3 0 1 8) (crow crow 2 5 0 1 8) (lanyard lanyard 6 4 0 9 12)))
    ;; ---- farther away ----
    (garrett country
     ("TTrrrrrTTT" "TTSWSDWTTT" "T..Y.:...T" "T....:...T" "T....:...T" "T.cC.:...T" "T....:...T" "TTTTTTTTTT")
     (:exits nil nil nil nil)
     (:doors (5 1 kitchen 4 6))
     (:things (look nil 3 2 fig 0 99)))
    (gate country
     ("rrrrrrrrrr" "SWSWDSWSWS" "L...:....L" "T...:....T" "T...:....T" "T...:..cCT" "T.B.:....T" "TTTTTTTTTT")
     (:exits nil nil nil nil)
     (:doors (4 1 rest-1 4 6 16))
     (:things (person pym 5 3 bell 15 16) (person sartori 6 5 sartori-3 15 16) (person tim 2 3 tim-3 15 16)))
    (drive country
     ("rrrrrrrrrr" "SWSWSWSWSW" ".........." ".........." ".........." ".........." ".........." "TTTTTTTTTT")
     (:exits nil nil nil nil)
     (:things (van van 7 2 0 17 17)))
    ;; ---- indoors ----
    (apartment home
     ("wwwnwwnwww" "_eit__xLk_" "_________k" "h__uuu____" "___uuu___h" "_________d" "kcC______d" "kwwwMwwwww")
     (:exits nil nil nil nil)
     (:doors (4 7 hall 7 1))
     (:things (item i-ruler 5 3 ruler 0 0 got-ruler) (person asleep 1 6 list 4 4) (person tamsin 1 6 not-yet 5 5)
              (person tamsin 7 4 thirty 8 8) (person tamsin 7 4 thirty-2 9 9)))
    (hall home
     ("wwDwwwwsww" "__________" "_h______h_" "__________" "____uu____" "____uu____" "_________x" "wwwwMwwwww")
     (:exits nil nil nil nil)
     (:doors (2 0 pell 4 6) (7 0 apartment 4 6) (4 7 yard 4 7))
     (:things (person pell 7 1 bring 3 3) (person lorraine 5 3 lorraine 6 6) (person pell 7 1 marjorie 7 7) (person lorraine 5 3 marjorie 7 7)
              (person pell 7 1 marjorie 6 6)))
    (pell home
     ("kkknkknkkk" "k________k" "k__tt____k" "k__tt__x_k" "k________k" "kcC____uuk" "k______uuk" "kkkkMkkkkk")
     (:exits nil nil nil nil)
     (:doors (4 7 hall 2 1))
     (:things (person pell 6 1 pell-shop 0 5) (person pell 6 1 pell-idle 6 10) (person pell 6 1 catalogued 11 11)
              (person pell 6 1 pell-idle 12 14) (person tamsin 2 5 tamsin-pell 12 12) (person tamsin 2 5 tamsin-find 13 14)
              (person i-laptop 3 2 plug 13 14) (person fergus 1 2 fergus 13 14) (person sartori 5 4 sartori-2 13 14)
              (person pym 8 4 pym 13 14)))
    (store shops
     ("wwwwwwwwww" "qqqq______" "____QQQ_QQ" "__________" "_qq_qq____" "__________" "_______x__" "wwwwMwwwww")
     (:exits nil nil nil nil)
     (:doors (4 7 pike-1 5 2))
     (:things (person fishman 7 2 fishman 5 5 got-salmon) (person fishman 7 2 fishman-2 5 99 (got-salmon))
              (item i-flour 0 5 flour 5 5 got-flour) (item i-butter 9 6 butter 5 5 got-butter)))
    (shop shops
     ("wwwwwwwwww" "qq_qq_qq__" "__________" "_tt____tt_" "__________" "___tt_____" "__________" "wwwwMwwwww")
     (:exits nil nil nil nil)
     (:doors (4 7 pike-2 4 2))
     (:things (person shopgirl 6 3 shopgirl 5 5 got-sweater) (person shopgirl 6 3 shopgirl-2 5 99 (got-sweater))))
    (kitchen home
     ("wnwwwwwnww" "eei_k_kk__" "__________" "___tt_____" "___tt____x" "__________" "h________h" "wwwwMwwwww")
     (:exits nil nil nil nil)
     (:doors (4 7 garrett 5 2))
     (:things (person sartori 6 3 sartori 12 12)))
    ;; ---- the storm drains ----
    (drain-1 drains
     ("wwwwwwwwww" "w__*__~~~w" "w_***_~~~w" "w__*______" "w_________" "w~~____*_w" "w~~___**_w" "wwwwwwwwww")
     (:exits nil nil nil drain-2)
     (:things (rat rat 2 4 0 0 99) (rat rat 5 5 0 0 99) (rat rat 8 5 0 0 99) (prize i-ball 4 4 ball 0 99 got-ball)))
    (drain-2 drains
     ("wwwwKwwwww" "w________w" "w_B______w" "__________" "__________" "w________w" "w_______Dw" "wwwwwwwwww")
     (:exits drain-5 nil drain-1 drain-3)
     (:doors (8 6 corner 3 6))
     (:things (look nil 6 0 drain-sign 0 99) (rat rat 3 5 0 0 99)))
    (drain-3 drains
     ("wwwwwwwUww" "w~~~~____w" "wX~~~____w" "_~~~~____w" "_________w" "w___~____w" "w_~~~~___w" "wwwwwwwwww")
     (:exits drain-6 nil drain-2 nil)
     (:things (rat rat 6 5 0 0 99) (rat rat 7 2 0 0 99)))
    (drain-4 drains
     ("wwwwwwwwww" "w~~~~____w" "w_B_~____w" "w___*_____" "w~~~~_____" "w~~~~____w" "w~~~~____w" "wwwwwwwwww")
     (:exits nil nil nil drain-5)
     (:things (look nil 7 0 raccoon-sign 0 99) (item i-flask 1 3 thermos 0 99 got-thermos) (rat rat 7 5 0 0 99)))
    (drain-5 drains
     ("wwwwUwwwww" "w________w" "w_~~__~~_w" "____*____w" "_________w" "w_~~__~~_w" "w________w" "wwwwKwwwww")
     (:exits drain-8 drain-2 drain-4 nil)
     (:things (rat rat 2 1 0 0 99) (rat rat 7 1 0 0 99) (rat rat 8 6 0 0 99) (null null 5 2 0 0 99)))
    (drain-6 drains
     ("wwwwwwwwww" "w________w" "w_~~__~~_w" "w_~____~_w" "w________w" "w_~~__~~_w" "w________w" "wwwwwww_ww")
     (:exits nil drain-3 nil nil)
     (:things (rat rat 1 1 0 0 99) (rat rat 8 1 0 0 99) (rat rat 4 2 0 0 99) (prize i-key 4 3 key 0 99 key-1)))
    (drain-8 drains
     ("wwwwwwwwww" "w________w" "w________w" "w________U" "w________w" "w________w" "w________w" "wwww_wwwww")
     (:exits nil drain-5 nil drain-9)
     (:things (raccoon raccoon 4 1 0 0 99) (prize i-sock 4 3 sock 9 9 got-sock)))
    (drain-9 drains
     ("wwwwwwwwww" "w________w" "w____D___w" "_________w" "w________w" "w____B___w" "w________w" "wwwwwwwwww")
     (:exits nil nil drain-8 nil)
     (:doors (5 2 corner 8 3))
     (:things (item i-bun 7 6 bun 0 99 got-bun-2)))
    ;; ---- the server ----
    (data-1 data
     ("wwwwwwwwww" "w________w" "w_tt__tt_w" "w_________" "w_________" "w_tt__tt_w" "w________w" "wwwwwwwwww")
     (:exits nil nil nil data-2)
     (:things (look nil 3 2 subjects 0 99) (look nil 6 2 visits 0 99) (outlier outlier 1 1 0 0 99) (outlier outlier 5 5 0 0 99)
              (null null 1 6 0 0 99) (prize i-key 5 3 key 0 99 key-2)))
    (data-2 data
     ("wwwwKwwwww" "w________w" "w_t____t_w" "__________" "__________" "w_t____t_w" "w_B_____Dw" "wwwwwwwwww")
     (:exits data-5 nil data-1 data-3)
     (:doors (8 6 pell 4 4)))
    (data-3 data
     ("wwwwUwwwww" "w____~~~~w" "w____~~~Xw" "_____~~~~w" "_____~__~w" "w____~~~~w" "w_tt_____w" "wwwwwwwwww")
     (:exits data-6 nil data-2 nil)
     (:things (look nil 3 6 labs 0 99) (outlier outlier 2 1 0 0 99) (null null 7 6 0 0 99)))
    (data-5 data
     ("wwwwKwwwww" "w________w" "w_B_t__t_w" "w__~~~~__w" "w__~~~~__w" "w________w" "w_t____t_w" "wwwwKwwwww")
     (:exits data-8 data-2 nil nil)
     (:things (look nil 4 2 adverse 0 99) (outlier outlier 1 3 0 0 99) (outlier outlier 8 3 0 0 99) (null null 8 1 0 0 99)))
    (data-6 data
     ("wwwwwwwwww" "w_tt__tt_w" "w________w" "w___~~___w" "w___~~___w" "w________w" "w________w" "wwww_wwwww")
     (:exits nil data-3 nil nil)
     (:things (look nil 3 1 dosing 0 99) (null null 1 2 0 0 99) (null null 8 2 0 0 99) (outlier outlier 6 5 0 0 99)
              (prize i-key 4 2 key 0 99 key-3)))
    (data-8 data
     ("wwwwUwwwww" "w________w" "w________w" "w________w" "w________w" "w________w" "w________w" "wwwwKwwwww")
     (:exits data-9 data-5 nil nil)
     (:things (blank blank 4 1 0 0 99)))
    (data-9 data
     ("wwwwwwwwww" "w________w" "w__tttt__w" "w________w" "w________w" "w_B____t_w" "w________w" "wwww_wwwww")
     (:exits nil data-8 nil nil)
     (:things (look nil 4 2 patches 0 99) (look nil 5 2 patches 0 99)))
    ;; ---- Catoctin Rest ----
    (rest-1 rest-home
     ("wwnwkwwsww" "wp____wKww" "w________w" "__________" "__________" "w_h____h_w" "w________w" "wwwwMwwwww")
     (:exits nil nil rest-2 rest-3)
     (:doors (7 0 rest-4 7 1) (4 7 gate 4 2))
     (:things (person loomis 4 2 loomis 16 16 met-loomis) (person loomis 4 2 loomis-2 16 16 (met-loomis)) (look nil 2 0 rest-sign 0 99)
              (lanyard lanyard 7 4 0 0 99)))
    (rest-2 rest-home
     ("wnwwnwwwnw" "w_______pw" "w_tt_____w" "w_tt_h____" "w_________" "w_______hw" "wph___*__w" "wwwwwwwwww")
     (:exits nil nil nil rest-1)
     (:things (lanyard lanyard 5 1 0 0 99) (lanyard lanyard 4 5 0 0 99) (prize i-key 6 3 key 0 99 key-4)))
    (rest-3 rest-home
     ("wwnwwnwwww" "w____tttXw" "w____ttttw" "______tttw" "_________w" "w_*_____pw" "w_____*__w" "wwwwwwwwww")
     (:exits nil nil rest-1 nil)
     (:things (lanyard lanyard 4 4 0 0 99) (lanyard lanyard 7 6 0 0 99) (prize i-key 3 2 key 0 99 key-5)))
    (rest-4 rest-home
     ("wwwnKwwsww" "w________w" "w_B______w" "__________" "__________" "w_p____p_w" "w________w" "wwnwwwwnww")
     (:exits rest-7 nil rest-5 rest-6)
     (:doors (7 0 rest-1 7 2))
     (:things (lanyard lanyard 3 5 0 0 99)))
    (rest-5 rest-home
     ("wwwwwwwwww" "w_**__*__w" "w_*_**___w" "w**_*_____" "w_*_______" "w**_*_*__w" "w________w" "wwwwwwwwww")
     (:exits nil nil nil rest-4)
     (:things (item i-bun 1 1 scone 0 99 got-scone) (lanyard lanyard 6 6 0 0 99)))
    (rest-6 rest-home
     ("wwwwwwwwww" "w_d_d_d__w" "w________w" "_________w" "_________w" "w_d_d_d__w" "w________w" "wwnwwnwwww")
     (:exits nil nil rest-4 nil)
     (:things (lanyard lanyard 5 2 0 0 99) (lanyard lanyard 7 6 0 0 99) (prize i-key 8 3 key 0 99 key-6)))
    (rest-7 rest-home
     ("wwwwKwwwww" "w________w" "w_p____p_w" "w________w" "w_B____*_w" "w________w" "w________w" "wwwwKwwwww")
     (:exits rest-8 rest-4 nil nil)
     (:things (lanyard lanyard 2 1 0 0 99) (lanyard lanyard 7 1 0 0 99) (lanyard lanyard 6 3 0 0 99) (item i-bun 8 4 bun 0 99 got-bun-3)))
    (rest-8 rest-home
     ("wnnwwwwwnw" "w________w" "w_dd__h__w" "w________w" "w________w" "w_p____p_w" "w________w" "wwwwKwwwww")
     (:exits nil rest-7 nil nil)
     (:things (person kerensa 6 3 kerensa 16 16)))
    ;; ---- the Tidal Basin ----
    (basin-1 basin
     ("~~~~~~~~~~" "~~~~~~~~~~" ".........." "....p....." "g12ggg12gg" "g34gpg34gg" "pggBgggpgg" "gggggggggg")
     (:exits nil nil nil basin-2)
     (:things (person pell 4 4 basin-pell 18 18) (person mother 5 5 basin-mother 18 18)))
    (basin-2 basin
     ("~~~~~~~~~~" "~~~~~~~~~~" "...p......" "......p..." "g12gg12gpg" "g34gg34ggg" "ggpggggggp" "gggggpgggg")
     (:exits nil nil basin-1 basin-3)
     (:things (person fergus 3 4 basin-fergus 18 18) (person priya 4 5 basin-priya 18 18) (person sartori 7 4 basin-sartori 18 18)))
    (basin-3 basin
     ("~~~~~~~~~~" "~~~~~~~~~~" "p...p..p.." "..p....p.." "gg12p12gpg" "gg34g34ggp" "gpggpggggg" "pggggggpgg")
     (:exits nil nil basin-2 nil)
     (:things (person kerensa 1 5 basin-kerensa 18 18) (person tamsin 7 3 none 18 18)))))

;;; ---- the checks ------------------------------------------------------------------------------------------------------------------------

(defun room (name) (or (position name *rooms* :key #'first :test #'string=) (error "There is no room ~S" name)))
(defun room-map (room) (third room))
(defun room-part (room part) (cdr (assoc part (cdddr room))))
(defun letter-at (room x y) (char (nth y (room-map room)) x))
(defun kind-of (room x y) (third (nth (piece (second room) (letter-at room x y)) (legend (second room)))))
(defun passable (room x y) (member (kind-of room x y) '(open breaks lock shutter)))

(defun check-rooms ()
  (dolist (r *rooms*)
    (let ((name (first r)))
      (unless (and (= 8 (length (room-map r))) (every (lambda (row) (= 10 (length row))) (room-map r)))
        (error "The map of ~A is not 10 by 8" name))
      ;; two rooms side by side have their openings in the same places, and lead back to each other
      (destructuring-bind (north south west east) (room-part r :exits)
        (flet ((check (other back n here there)
                 (when other
                   (let ((o (nth (room other) *rooms*)))
                     (unless (eq name (nth back (room-part o :exits))) (error "~A leads to ~A, which does not lead back" name other))
                     (dotimes (i n)
                       (unless (eq (not (passable r (funcall here i 0) (funcall here i 1))) (not (passable o (funcall there i 0) (funcall there i 1))))
                         (error "~A and ~A do not fit together at ~D" name other i)))))))
          (check north 1 10 (lambda (i c) (if (= c 0) i 0)) (lambda (i c) (if (= c 0) i 7)))
          (check south 0 10 (lambda (i c) (if (= c 0) i 7)) (lambda (i c) (if (= c 0) i 0)))
          (check west 3 8 (lambda (i c) (if (= c 0) 0 i)) (lambda (i c) (if (= c 0) 9 i)))
          (check east 2 8 (lambda (i c) (if (= c 0) 9 i)) (lambda (i c) (if (= c 0) 0 i)))))
      (dotimes (y 8)
        (dotimes (x 10)
          (when (and (eq (kind-of r x y) 'door) (not (find (list x y) (room-part r :doors) :test #'equal :key (lambda (d) (subseq d 0 2)))))
            (error "The door of ~A at ~D ~D leads nowhere" name x y))))
      (loop for (x y to tx ty) in (room-part r :doors)
            do (unless (eq (kind-of r x y) 'door) (error "~A has no door at ~D ~D" name x y))
               (unless (eq (kind-of (nth (room to) *rooms*) tx ty) 'open) (error "The door of ~A to ~A ends in a wall" name to)))
      (loop for (kind nil x y nil from to) in (room-part r :things)
            do (unless (<= 0 from to 99) (error "Something in ~A has no time to be there" name))
               (when (and (not (eq kind 'look)) (not (member (kind-of r x y) '(open low)))) (error "The ~A of ~A at ~D ~D is in a wall" kind name x y)))
      ;; no more than the engine can hold at once
      (dotimes (stage 19)
        (let ((here (remove-if-not (lambda (th) (<= (sixth th) stage (seventh th))) (room-part r :things))))
          (when (> (length here) 7) (error "Too much is going on in ~A at stage ~D" name stage))
          (when (> (loop for s in (remove-duplicates (remove nil (mapcar #'second here))) sum (if (member s '(lanyard raccoon blank van)) 4 2)) 13)
            (error "Too many pictures are needed in ~A at stage ~D" name stage)))))))
(check-rooms)

;;; ---- the tables ------------------------------------------------------------------------------------------------------------------------

(defconst +rooms+ (length *rooms*))
(defmacro define-rooms ()
  `(progn ,@(loop for (name) in *rooms* for i from 0 collect `(defconst ,(intern (format nil "+IN-~A+" name)) ,i))))
(define-rooms)

(defun spot (x y) (+ x (* 10 y)))

(defdata room-ground (array u8 +rooms+ 80)
  (loop for r in *rooms* append (loop for row in (room-map r) append (map 'list (lambda (c) (piece (second r) c)) row))))
(defdata room-area u8 (loop for r in *rooms* collect (area (second r))))
(defdata room-exit (array u8 +rooms+ 4)                 ; in the order of the directions: down, up, left, right
  (loop for r in *rooms*
        append (destructuring-bind (north south west east) (room-part r :exits)
                 (mapcar (lambda (e) (if e (room e) 255)) (list south north west east)))))
;; The names at the top of the screen: one for each area, except where a room has its own.
(defparameter *room-names*
  '((court "HALPINE COURT") (street "TWINBROOK") (shops "ROCKVILLE PIKE") (drains "THE STORM DRAINS") (data "THE SERVER")
    (rest-home "CATOCTIN REST") (basin "THE TIDAL BASIN") (gate "CATOCTIN REST") (drive "CATOCTIN REST") (apartment "APARTMENT 2B")
    (hall "THE STAIRWELL") (pell "MRS. PELL'S") (garrett "GARRETT PARK") (kitchen "GARRETT PARK")
    (pike-1 "ROCKVILLE PIKE") (pike-2 "ROCKVILLE PIKE")))
(defparameter *names* (remove-duplicates (mapcar #'second *room-names*) :test #'string=))
(macrolet ((names () `(deftexts room-names ,@*names*))) (names))
(defdata room-name u8
  (loop for r in *rooms*
        collect (position (second (or (assoc (first r) *room-names*) (assoc (second r) *room-names*) (error "~A has no name" (first r))))
                          *names* :test #'string=)))
;; What opens the shutters and brings the prize: 0 there is none, 1 no enemy is left, 2 the switch.
(defdata room-rule u8
  (loop for r in *rooms*
        collect (flet ((has (c) (some (lambda (row) (find c row)) (room-map r))))
                  (cond ((member (second r) '(court street country shops home basin)) 0)
                        ((has #\X) 2)
                        ((or (has #\U) (find 'prize (room-part r :things) :key #'first)) 1)
                        (t 0)))))
(defdata room-boss bool
  (loop for r in *rooms* collect (and (intersection '(raccoon blank van) (mapcar #'first (room-part r :things))) t)))

(defparameter *doors*
  (loop for r in *rooms* for i from 0
        append (loop for (x y to tx ty stage) in (room-part r :doors) collect (list i (spot x y) (room to) (spot tx ty) (or stage 0)))))
(defconst +doors+ (length *doors*))
(defdata door-room u8 (mapcar #'first *doors*))
(defdata door-spot u8 (mapcar #'second *doors*))
(defdata door-to u8 (mapcar #'third *doors*))
(defdata door-at u8 (mapcar #'fourth *doors*))
(defdata door-stage u8 (mapcar #'fifth *doors*))

;; A lock at the edge of a room is the same as the one in the next room.
(defparameter *locks*
  (let ((locks nil) (n 0))
    (loop for r in *rooms* for i from 0
          do (dotimes (y 8)
               (dotimes (x 10)
                 (when (and (eq (kind-of r x y) 'lock) (not (find (list i (spot x y)) locks :key #'cdr :test #'equal)))
                   (push (list n i (spot x y)) locks)
                   (let ((north (first (room-part r :exits))) (south (second (room-part r :exits))))
                     (cond ((and (= y 0) north) (push (list n (room north) (spot x 7)) locks))
                           ((and (= y 7) south) (push (list n (room south) (spot x 0)) locks))))
                   (incf n)))))
    (nreverse locks)))
(defconst +locks+ (length *locks*))
(defdata lock-number u8 (mapcar #'first *locks*))
(defdata lock-room u8 (mapcar #'second *locks*))
(defdata lock-spot u8 (mapcar #'third *locks*))

(defun thing-row (thing)
  "Kind, sheet, spot, what, from, to, flag."
  (destructuring-bind (kind sheet x y what from to &optional flag) thing
    (list (position kind *things*) (if sheet (sheet sheet) 0) (spot x y)
          (cond ((member kind '(person look)) (say what))
                ((member kind '(item prize)) (or (position what *items*) (error "What is ~S?" what)))
                (t 0))
          from to
          (cond ((null flag) 0)
                ((consp flag) (+ 64 (position (car flag) *flags*)))
                (t (or (position flag *flags*) (error "There is no flag ~S" flag)))))))
(defconst +thing-count+ (reduce #'+ (mapcar (lambda (r) (length (room-part r :things))) *rooms*)))
(defdata things (array u8 +thing-count+ 7)
  (loop for r in *rooms* append (mapcan #'thing-row (copy-list (room-part r :things)))))
(defdata thing-start u8
  (let ((n 0)) (cons 0 (loop for r in *rooms* collect (incf n (length (room-part r :things)))))))
