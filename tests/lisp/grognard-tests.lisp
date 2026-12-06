;;;; grognard-tests.lisp -- Grognard, the square-and-counter wargame: the engine's rules and the window.  The tests are in the
;;;; GROGNARD package, like the code; the shared helpers of games-tests.lisp (loaded before this) are named with CL::.

(in-package :grognard)

;;; ---- Grognard -------------------------------------------------------------------------------------------------

(defparameter *grog-drill*
  ;; a small field for the rules: woods at 0402, a road along row 5, Blue at 0203 and Red at 0403
  (make-grog-scenario :id 'drill :title "Drill" :subtitle "a test"
                    :sides '((:id :blue :name "Blue" :colour "#2040a0") (:id :red :name "Red" :colour "#a02020"))
                    :turns 2 :stack 2 :step-vp 1
                    :map '("......" "...f.." "......" "......" "......")
                    :roads '((:road "0105" "0605"))
                    :objectives '(("0603" :name "Hill" :vp 5 :owner :red))
                    :units '((:id :b1 :side :blue :a 4 :d 4 :m 3 :sq "0203")
                             (:id :r1 :side :red :a 2 :d 2 :m 3 :sq "0403"))))

(deftest grognard-engine
  ;; squares
  (is-equal 705 (grog-parse "0705"))
  (is-equal "0705" (grog-square-name 705))
  (is-equal 8 (length (grog-neighbours 303)))
  (is-equal 2 (grog-distance 101 303))
  (let ((l (grog-line 101 503)))
    (is-equal 5 (length l))
    (is-equal 503 (car (last l)))
    (is (loop for (a b) on l while b always (= 1 (grog-distance a b)))))
  ;; combat results
  (let ((r (grog-parse-result "D1R"))) (is-equal '(0 1 1) (list (getf r :a) (getf r :d) (getf r :retreat))))
  (is-equal '(1 1) (let ((r (grog-parse-result "EX"))) (list (getf r :a) (getf r :d))))
  (is-equal 2 (getf (grog-parse-result "A2") :a))
  (is (getf (grog-parse-result "DE") :de))
  ;; the drill: moving, zones of control, terrain and roads
  (let* ((e (grog-new-engine *grog-drill*)) (b (grog-unit e :b1)) (r (grog-unit e :r1)) (reach (grog-reachable e b)))
    (is (eq :blue (grog-side e)))
    (is-equal 1 (car (gethash 303 reach)))                ; into Red's zone of control...
    (is (null (gethash 503 reach)))                       ; ...but not through it, nor next to Red again beyond
    (is-equal 1.5 (car (gethash 102 reach)))              ; a diagonal step costs half again
    (is-equal 2 (car (gethash 201 reach)))
    (is (null (gethash 403 reach)))                       ; Red's own square
    (is (= 1/2 (grog-enter-cost e b 105 205)))              ; along the road
    (is-equal 2 (grog-enter-cost e b 401 402))              ; into the woods
    (is (eq :all (grog-visible e :blue)))                   ; no fog of war here
    (is (grog-move e b 303))
    (is-equal 0 (grog-unit-mp b))                           ; stopped by the zone of control
    (grog-end-phase e)
    (is (eq :combat (grog-engine-phase e)))
    (is-equal '(403) (grog-targets e))
    (let ((o (grog-odds e 403 (list b))))
      (is-equal "2:1" (getf o :label))
      (is-equal 4 (getf o :att)))
    ;; a 6 on 2:1 is D2R: Red is destroyed, and Blue may advance
    (let ((f (grog-resolve e 403 (list b) nil 6)))
      (is-equal 2 (grog-fight-dlost f))
      (is (not (grog-alive-p r)))
      (is (grog-fight-vacated f))
      (is-equal (list b) (grog-advance e (grog-fight-advance f) 403))
      (is-equal 403 (grog-unit-square b))
      (is-equal 2 (grog-vp e :blue)))                       ; a point for each of Red's lost steps
    (grog-end-phase e)
    (is (eq :red (grog-side e)))
    (grog-end-phase e) (grog-end-phase e)                     ; Red has nothing left
    (is-equal 2 (grog-engine-turn e))
    (is (grog-move e b 503))
    (is (grog-move e b 603))                                ; the hill
    (is (eq :blue (grog-control e 603)))
    (dotimes (i 4) (grog-end-phase e))
    (is (grog-engine-over e))
    (is (eq :blue (grog-engine-winner e))))
  ;; Cowpens, computer against computer, to the end
  (let* ((e (grog-new-engine 'cowpens)) (ais (list (grog-make-ai e :am) (grog-make-ai e :br))))
    (is (member (grog-play-out e ais) '(:am :br)))
    (is (grog-engine-over e))
    (is (search "victory" (grog-engine-result e)))))

(deftest grognard-small-screen
  ;; a phone: the map doesn't fit beside the panel, so part of it shows and it scrolls
  (multiple-value-bind (wm lw) (make-test-wm 24 64)
    (declare (ignore lw))
    (let ((*graphics* nil))
      (type-line wm ":games grognard")
      (let ((w (find-game-window wm 'grognard)))
        (game-action w (cons :scenario (grog-find-scenario 'pickett)))
        (wm-feed wm "1")                                   ; the Confederates
        (wm-draw wm)
        (let ((e (gw-engine w)))
          (is (gw-map-clipped-p w))
          (is (screen-has wm "[◀]"))
          (is-equal '(0 0) (gw-view w))
          (flet ((at (c r) (destructuring-bind (x0 y0 sw sh vx vy nc nr) (gw-origin w)
                             (declare (ignore nc nr vx vy))
                             (values (+ (window-x w) 1 x0 (* sw c)) (+ (window-y w) 1 y0 (* sh r))))))
            ;; Shift+Right, and the button, scroll right
            (wm-handle-event wm (list :key :right +shift+))
            (wm-draw wm)
            (let ((vx (first (gw-view w))))
              (is (> vx 0))
              (game-action w :map-left)
              (wm-draw wm)
              (is (< (first (gw-view w)) vx)))
            ;; dragging the map scrolls it, and does nothing else
            (setf (gw-view w) (list 0 0))
            (wm-draw wm)
            (multiple-value-bind (x y) (at 4 2)
              (multiple-value-bind (x1 y1) (at 1 0)
                (wm-handle-event wm (list :mouse :press x y 0 0))
                (wm-handle-event wm (list :mouse :drag x1 y1 0 0))
                (wm-handle-event wm (list :mouse :release x1 y1 0 0))))
            (is-equal 3 (first (gw-view w)))
            (is (null (gw-selected w)))
            (is (null (gw-inspect w)))
            ;; a tap still chooses a unit, and the view goes to it
            (let ((u (car (grog-alive e :cs))))
              (multiple-value-bind (vx vy) (values (first (gw-view w)) (second (gw-view w)))
                (setf (gw-view w) (list (max 0 (min (- (grog-col (grog-unit-square u)) 2) (- (grog-engine-cols e) (nth 6 (gw-origin w)))))
                                        (max 0 (min (- (grog-row (grog-unit-square u)) 2) (- (grog-engine-rows e) (nth 7 (gw-origin w))))))))
              (wm-draw wm)
              (destructuring-bind (x0 y0 sw sh vx vy nc nr) (gw-origin w)
                (declare (ignore x0 y0 sw sh nc nr))
                (multiple-value-bind (x y) (at (- (grog-col (grog-unit-square u)) 1 vx) (- (grog-row (grog-unit-square u)) 1 vy))
                  (wm-handle-event wm (list :mouse :press x y 0 0))
                  (wm-handle-event wm (list :mouse :release x y 0 0))))
              (is (gw-selected w))
              ;; the selection is followed: scrolled far off, a new choice brings it back
              (gw-clear w)
              (setf (gw-view w) (list 0 0))
              (gw-select w u)
              (wm-draw wm)
              (destructuring-bind (x0 y0 sw sh vx vy nc nr) (gw-origin w)
                (declare (ignore x0 y0 sw sh))
                (is (< vx (grog-col (grog-unit-square u)) (+ vx nc 1)))
                (is (< vy (grog-row (grog-unit-square u)) (+ vy nr 1)))))))
        ;; in graphics squares stay big enough to see, and the picture is of the part in view
        (let ((*graphics* :kitty))
          (let ((layout (game-layout w 60 22)))
            (is layout)
            (is (gw-map-clipped-p w))
            (destructuring-bind (id x y cols rows) (car layout)
              (declare (ignore id x y))
              (let ((img (make-image (* 4 cols) (* 8 rows))))
                (game-render w :map img)
                (is (> (image-width img) 0)))))))))
  t)

(deftest grognard-window
  (multiple-value-bind (wm lw) (make-test-wm 40 130)
    (declare (ignore lw))
    (let ((*graphics* nil))
      (type-line wm ":games grognard")
      (let ((w (find-game-window wm 'grognard)))
        (is w)
        (wm-draw wm)
        (is (screen-has wm "Grognard: battles on squares"))
        (is (screen-has wm "[Cowpens]"))
        (is (screen-has wm "Play the Americans"))
        (wm-feed wm "2")                                  ; the Americans, who move first
        (let ((e (gw-engine w)))
          (wm-draw wm)
          (is (screen-has wm "Americans: movement (you)"))
          (flet ((click (square)
                   (destructuring-bind (x0 y0 sw sh vx vy nc nr) (gw-origin w)
                     (declare (ignore nc nr))
                     (let ((x (+ (window-x w) 1 x0 (* sw (- (grog-col square) 1 vx))))
                           (y (+ (window-y w) 1 y0 (* sh (- (grog-row square) 1 vy)))))
                       (wm-handle-event wm (list :mouse :press x y 0 0))
                       (wm-handle-event wm (list :mouse :release x y 0 0))))))
            (click (grog-parse "0706"))
            (is (eq :md (grog-unit-id (gw-selected w))))
            (wm-draw wm)
            (is (screen-has wm "The Maryland Continentals"))
            (click (grog-parse "0707"))
            (is-equal (grog-parse "0707") (grog-unit-square (grog-unit e :md))))
          (wm-feed wm "e")
          (is (eq :am (grog-side e)))                       ; combat: it waits for the player even with nothing to attack
          (is (eq :combat (grog-engine-phase e)))
          (unless (grog-targets e)
            (wm-draw wm)
            (is (screen-has wm "Nothing to attack.")))
          (cl::%frames wm 5)
          (is (eq :am (grog-side e)))
          (wm-feed wm "e")
          (is (eq :br (grog-side e)))
          ;; the computer plays the British, waiting after each move it shows until a key or click
          (let ((waits 0))
            (loop repeat 600 until (eq (grog-side e) :am)
                  do (if (gw-waiting w)
                         (let ((n (length (grog-engine-log e))) (last (gw-last w)))
                           (when (= waits 0)
                             (cl::%frames wm 5)                  ; nothing happens while it waits
                             (is (gw-waiting w))
                             (is-equal n (length (grog-engine-log e)))
                             (is (equal last (gw-last w)))
                             (wm-draw wm)
                             (is (screen-has wm "[Continue]"))
                             (is (screen-has wm (let ((m (car (gw-waiting w)))) (subseq m 0 (min 14 (length m)))))))
                           (incf waits)
                           (wm-feed wm (if (evenp waits) " " "x")))
                         (cl::%frames wm 1)))
            (is (> waits 0)))
          (is (eq :am (grog-side e)))
          (is-equal 2 (grog-engine-turn e))
          ;; a click on an enemy unit (all a touch screen can do) shows its strengths
          (let ((sq (loop for u in (grog-alive e :br) when (grog-sees-p e :am u) return (grog-unit-square u))))
            (is sq)
            (when sq
              (destructuring-bind (x0 y0 sw sh vx vy nc nr) (gw-origin w)
                (declare (ignore nc nr))
                (setf (gw-view w) (list vx vy))
                (let ((x (+ (window-x w) 1 x0 (* sw (- (grog-col sq) 1 vx))))
                      (y (+ (window-y w) 1 y0 (* sh (- (grog-row sq) 1 vy)))))
                  (wm-handle-event wm (list :mouse :press x y 0 0))
                  (wm-handle-event wm (list :mouse :release x y 0 0))))
              (let ((u (gw-inspected w)))
                (is u)
                (is (eq :br (and u (grog-unit-side u))))
                (wm-draw wm)
                (is (screen-has wm (format nil "~A  ~A" (grog-unit-name u) (grog-unit-type-name u)))))
              (is (eq :am (grog-side e)))                   ; looking is not doing
              (wm-feed wm (string (code-char 27)))
              (is (null (gw-inspect w)))))
          ;; the log scrolls back to events that no longer fit
          (dotimes (i 60) (grog-say e "Event number ~D." i))
          (wm-draw wm)
          (is (screen-has wm "Event number 59."))
          (is (not (screen-has wm "Event number 3.")))
          (is (screen-has wm "[Older]"))
          (dotimes (i 30) (wm-feed wm (format nil "~C[5~~" (code-char 27))))       ; PgUp
          (wm-draw wm)
          (let ((first (subseq (car (last (grog-engine-log e))) 0 12)))       ; back to the start of the game
            (is (screen-has wm first))
            (is (not (screen-has wm "Event number 59.")))
            (let ((back (gw-log-back w)))
              (is (> back 0))
              (grog-say e "Something new.")                 ; scrolled back, the view stays put
              (wm-draw wm)
              (is (screen-has wm first))
              (is (> (gw-log-back w) back))))
          (window-scroll-by w -1000)                      ; the wheel, down to the newest
          (wm-draw wm)
          (is-equal 0 (gw-log-back w))
          (is (screen-has wm "Something new."))
          ;; NATO symbols or pictures
          (is (eq :nato (gw-current-style w)))
          (wm-draw wm)
          (is (screen-has wm "[Icons]"))
          (wm-feed wm "p")
          (is (eq :pictures (gw-current-style w)))
          (wm-draw wm)
          (is (screen-has wm "♟"))                        ; soldiers
          (is (screen-has wm "[NATO]"))
          (let ((img (make-image 60 40)))
            (dolist (pic '(:infantry :horse :artillery :armor :mech :recon :antitank :engineer :hq
                           :archer :hero :wizard :troll :wyvern :undead :sheep))
              (is (gw-draw-picture img pic 0 0 60 40 (rgb 255 255 255) (rgb 128 128 128)))))
          (wm-feed wm "p")
          (is (eq :nato (gw-current-style w)))
          (wm-feed wm "h")
          (wm-draw wm)
          (is (screen-has wm "HOW TO PLAY"))
          (wm-feed wm "h")
          (is (eq :play (gw-state w))))
        (wm-feed wm "n")
        (wm-draw wm)
        (is (screen-has wm "Choose a battle"))
        ;; Nightspire: chosen, watched for a while, its map drawn as a picture
        (is (screen-has wm "[Nightspire]"))
        (is (screen-has wm "[Pickett's Charge]"))
        (game-action w (cons :scenario (grog-find-scenario 'nightspire)))
        (wm-draw wm)
        (is (screen-has wm "Witch-King"))
        (wm-feed wm "4")
        (let ((e (gw-engine w)))
          (is (eq 'nightspire (grog-scenario-id (grog-engine-scenario e))))
          (is (eq :pictures (gw-current-style w)))
          (wm-draw wm)
          (is (screen-has wm "♔"))                        ; a hero, in text
          (loop repeat 300 until (= 2 (grog-engine-turn e))
                do (if (gw-waiting w) (wm-feed wm " ") (cl::%frames wm 1)))
          (is-equal 2 (grog-engine-turn e))
          (wm-draw wm)
          (let ((img (make-image 360 240)))
            (game-render w :map img)
            (is (> (image-width img) 0))))
        (wm-feed wm "q")
        (is (null (find-game-window wm)))))))

(deftest grognard-officers-advance
  ;; an officer left with no one after the men advance goes with them; with others still there, stays
  (let* ((e (grog-new-engine 'nightspire)) (hero (grog-unit e :aldric)) (a (grog-unit e :knights1)) (b (grog-unit e :wardens))
         (from (grog-unit-square hero))
         (to (find-if (lambda (n) (let ((tr (grog-terrain e n))) (and tr (not (getf tr :impassable)) (null (grog-at e n)))))
                      (grog-neighbours from))))
    (is to)
    (setf (grog-unit-square a) from)
    (is (member hero (grog-advance e (list a) to)))
    (is-equal to (grog-unit-square hero))
    (is-equal to (grog-unit-square a))
    ;; again, with a second unit staying behind
    (setf (grog-unit-square a) from (grog-unit-square hero) from (grog-unit-square b) from)
    (is-equal (list a) (grog-advance e (list a) to))
    (is-equal from (grog-unit-square hero)))
  ;; Morgan at Cowpens too
  (let* ((e (grog-new-engine 'cowpens)) (m (grog-unit e :morgan)) (from (grog-unit-square m))
         (u (find-if (lambda (x) (and (eq (grog-unit-side x) :am) (not (eq x m)))) (grog-alive e)))
         (to (find-if (lambda (n) (let ((tr (grog-terrain e n))) (and tr (not (getf tr :impassable)) (null (grog-at e n)))))
                      (grog-neighbours from))))
    (dolist (x (grog-at e from :am)) (unless (eq x m) (setf (grog-unit-square x) (grog-unit-square u))))
    (setf (grog-unit-square u) from)
    (grog-advance e (list u) to)
    (is-equal to (grog-unit-square m))))

(deftest grognard-nightspire
  (let* ((e (grog-new-engine 'nightspire)))
    (flet ((u (id) (grog-unit e id))
           (shift (o name) (find name (getf o :shifts) :key #'cdr :test #'string=)))
      (is (eq :pictures (grog-scenario-style (grog-find-scenario 'nightspire))))
      (is (eq :al (grog-side e)))
      ;; Nightspire can be attacked from only three squares
      (is-equal 3 (count-if (lambda (n) (let ((tr (grog-terrain e n))) (and tr (not (getf tr :impassable)))))
                            (grog-neighbours 1806)))
      ;; elves in Silverwood, dwarves in the Ironhills; the wyvern flies over the river
      (is-equal 1 (grog-enter-cost e (u :wardens) 302 202))
      (is-equal 4 (grog-enter-cost e (u :knights1) 302 202))
      (is-equal 1 (grog-enter-cost e (u :axes1) 411 311))
      (is-equal 2 (grog-enter-cost e (u :maa1) 411 311))
      (is-equal 1 (grog-enter-cost e (u :wyvern) 905 1005))
      (is (null (grog-enter-cost e (u :maa1) 905 1005)))
      ;; at night only elves see past the next square
      (is-equal 2 (grog-spot-in e (u :knights1)))
      (setf (grog-engine-turn e) 4)
      (is-equal 1 (grog-spot-in e (u :knights1)))
      (is-equal 2 (grog-spot-in e (u :wardens)))
      (setf (grog-engine-turn e) 1)
      ;; heroes lead attacks from their square and stiffen the square they defend
      (setf (grog-unit-square (u :orcs1)) 506 (grog-engine-phase e) :combat)
      (grog-changed e)
      (is (equal '(1 . "Aldric leads") (shift (grog-odds e 506 (list (u :knights1))) "Aldric leads")))
      (is (null (shift (grog-odds e 506 (list (u :knights2))) "Aldric leads")))
      (setf (grog-unit-square (u :uzgar)) 506)
      (grog-changed e)
      (is (equal '(-1 . "Uzgar defends") (shift (grog-odds e 506 (list (u :knights1))) "Uzgar defends")))
      (is (search "A hero" (format nil "~{~A ~}" (nightspire-unit-notes e (u :aldric)))))
      ;; a hero falls: their people lose heart
      (grog-eliminate e (u :aldric))
      (is (member :men (grog-flag e :fallen)))
      (is (shift (grog-odds e 506 (list (u :knights2))) "their hero has fallen"))
      ;; sheep: no fight in them, until the spell is broken
      (let ((k (u :knights2)))
        (nightspire-ensheep e k (u :vesska))
        (is (nightspire-sheep-p e k))
        (is-equal 0 (grog-attack k))
        (is (eq :sheep (grog-get k :picture)))
        (is (not (grog-can-attack-p e k)))
        (grog-eliminate e (u :vesska))                    ; her spells die with her
        (is (not (nightspire-sheep-p e k)))
        (is-equal 6 (grog-attack k)))
      (let ((w (u :wardens)))                             ; next to Lady Elowen at the start of the Alliance turn
        (nightspire-ensheep e w (u :malgrith))
        (nightspire-on-turn e :al)
        (is (not (nightspire-sheep-p e w))))
      ;; spells take power: Morrowgast raises the dead, the Witch-King casts Sheep at what comes near
      (setf (grog-unit-square (u :maa1)) 1506)
      (grog-changed e)
      (setf (nightspire-power e (u :malgrith)) 3)
      (nightspire-spells e)
      (is (grog-alive-p (u :risen1)))
      (is-equal 1 (nightspire-power e (u :morrowgast)))
      (is (find-if (lambda (ev) (and (eq (car ev) :spell) (eq (second ev) :malgrith) (eq (third ev) :sheep)))
                   (grog-engine-events e)))
      (is-equal 0 (nightspire-power e (u :malgrith)))
      ;; holding Nightspire at the end of a turn wins at once
      (setf (gethash 1806 (grog-engine-control e)) :al)
      (nightspire-on-end-turn e)
      (is (grog-engine-over e))
      (is (eq :al (grog-engine-winner e)))))
  ;; computer against computer, to the end
  (let* ((e (grog-new-engine 'nightspire)) (ais (list (grog-make-ai e :al) (grog-make-ai e :dh))))
    (is (member (grog-play-out e ais) '(:al :dh)))
    (is (grog-engine-over e))
    (is (search "victory" (grog-engine-result e)))))

(deftest grognard-pickett
  (let ((e (grog-new-engine 'pickett)))
    (flet ((u (id) (grog-unit e id))
           (shift (o name) (find name (getf o :shifts) :key #'cdr :test #'string=)))
      (is (eq :cs (grog-side e)))
      (is-equal "2:00 PM" (nth-value 1 (pickett-turn-name 1)))
      (is-equal "4:15 PM" (nth-value 1 (pickett-turn-name 10)))
      ;; the stone wall, with its angle, as edges of the squares behind it
      (is (member '(:wall . :n) (grog-edges e 1306) :test #'equal))
      (is (grog-across-p e 1206 1306 :wall))              ; from the west
      (is (grog-across-p e 1305 1306 :wall))              ; into the Angle from the north
      (is (grog-across-p e 1205 1306 :wall))              ; and diagonally
      (is (not (grog-across-p e 1406 1306 :wall)))        ; from behind it
      (is (not (grog-across-p e 1305 1306 :fence)))
      ;; the fences along the Emmitsburg Road cost a point to cross it, but not along it
      (let* ((r (find-if (lambda (r) (let ((n (+ r 100)))
                                       (and (%pickett-east-p n) (grog-on-map-p e n) (not (grog-road e r n))
                                            (not (getf (grog-terrain e n) :impassable)))))
                         *pickett-road*))
             (n (+ r 100)) (base (getf (getf (grog-terrain e n) :move) :foot)))
        (is-equal (+ 1 base) (grog-enter-cost e (u :kemper) r n))
        (is (not (%pickett-east-p (- r 100))))
        (is-equal (getf (getf (grog-terrain e r) :move) :foot) (grog-enter-cost e (u :kemper) (- r 100) r)))
      ;; the infantry wait in the woods for the cannonade; the guns don't
      (is (grog-held-p e (u :kemper)))
      (is (not (grog-held-p e (u :alex1))))
      (is (= 0 (hash-table-count (grog-reachable e (u :kemper)))))
      ;; the wall and canister in an assault; range in a bombardment
      (setf (grog-unit-square (u :kemper)) 1206)
      (grog-changed e)
      (is (shift (grog-odds e 1306 (list (u :kemper))) "the stone wall"))
      (is (null (shift (grog-odds e 1306 (list (u :kemper))) "canister")))
      (is (shift (grog-odds e 1307 (list (u :kemper))) "canister"))
      (is (equal '(-3 . "long range") (shift (grog-odds e 1306 nil (list (u :alex1))) "long range")))
      ;; one defending battery fires back
      (is-equal 1 (length (getf (grog-odds e 1306 (list (u :kemper))) :backing)))
      ;; after the cannonade the Confederate guns fire every other turn
      (is (grog-can-support-p e (u :alex1)))
      (setf (grog-engine-turn e) 3)
      (is (not (eq (pickett-short-p e (u :alex1)) (progn (setf (grog-engine-turn e) 4) (pickett-short-p e (u :alex1))))))
      (is (search "ammunition" (format nil "~{~A~}" (pickett-unit-notes e (u :alex1)))))))
  ;; computer against computer, to the end
  (let* ((e (grog-new-engine 'pickett)) (ais (list (grog-make-ai e :cs) (grog-make-ai e :us))))
    (is (member (grog-play-out e ais) '(:cs :us)))
    (is (search "victory" (grog-engine-result e)))))
