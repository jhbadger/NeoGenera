;;;; 87-grognard.lisp -- Grognard: square-and-counter wargames.  The board, the rules and the computer player.
;;;;
;;;; A Lisp sibling of the Grognard hex-and-counter engine, played on squares instead of hexes.  A battle is a
;;;; scenario (DEFINE-GROGNARD-SCENARIO): a map drawn as rows of characters, the sides, the counters, the objectives
;;;; and any rules of its own, given as hook functions.  The engine knows nothing about screens, so the window
;;;; (87-grognard-window.lisp), the computer player and the tests all play through the same calls:
;;;;
;;;;   (grog-reachable e unit)               where a unit can move this phase: square -> (cost . parent)
;;;;   (grog-move e unit square)             move it there
;;;;   (grog-attackers-for e square), (grog-supporters-for e square)
;;;;   (grog-odds e square attackers guns)  the odds and column shifts
;;;;   (grog-resolve e square attackers guns)  fight it out
;;;;   (grog-advance e units square)         take ground after a fight
;;;;   (grog-end-phase e)                    movement -> combat -> the other side
;;;;
;;;; The squares.  A square is the integer COL*100+ROW, columns and rows counted from 1, so "0705" is column 7, row
;;;; 5.  Each square has eight neighbours; a diagonal step costs half as much again as a straight one (except along a
;;;; road), and distances (ranges, spotting) count diagonal steps as one.  Zones of control cover all eight
;;;; neighbours, and a unit attacks or is attacked across any of them.
;;;;
;;;; The sequence of play is the classic one.  Each turn every side in ORDER takes a player turn: reinforcements
;;;; arrive and supply is traced, then it moves (entering an enemy zone of control stops a unit, except where friendly
;;;; units already stand; stacking is limited), then it attacks (adjacent units combine against one square, artillery
;;;; in range adds its strength, as does the defender's within range of the square attacked; odds and terrain pick a
;;;; column of the combat results table, a die picks the row).  Losses are taken in steps; defenders who must retreat
;;;; and can't, stand, and lose one more step between them.

(in-package :cl)

;;; Grognard lives in its own package, so that its many internal names (squares, units, the combat table, the computer player, the
;;; window's drawing code) stay out of the general namespace.  Everything in lisp/ui/87-grognard*.lisp is in GROGNARD; what is
;;; exported is what a scenario author or a program playing a battle needs.
(defpackage :grognard
  (:use :common-lisp)
  (:export #:grognard #:define-grognard-scenario #:make-grog-scenario #:grog-find-scenario #:grog-new-engine
           #:grog-reachable #:grog-move #:grog-attackers-for #:grog-supporters-for #:grog-odds #:grog-resolve #:grog-advance
           #:grog-end-phase #:grog-make-ai #:grog-play-out))

(in-package :grognard)

;;; ---- squares --------------------------------------------------------------------------------------------------

(defun grog-sq (col row) (+ (* col 100) row))
(defun grog-col (s) (floor s 100))
(defun grog-row (s) (mod s 100))

(defun grog-parse (x)
  "A square from \"0705\" (column 7, row 5) or an integer."
  (if (integerp x) x (parse-integer x)))

(defun grog-square-name (s) (format nil "~2,'0D~2,'0D" (grog-col s) (grog-row s)))

(defparameter *grog-directions* '((0 . -1) (1 . 0) (0 . 1) (-1 . 0) (1 . -1) (1 . 1) (-1 . 1) (-1 . -1)))

(defun grog-neighbours (s)
  "The eight squares around S (some may be off the map)."
  (let ((c (grog-col s)) (r (grog-row s)))
    (mapcar (lambda (d) (grog-sq (+ c (car d)) (+ r (cdr d)))) *grog-directions*)))

(defun grog-distance (a b)
  "Steps from A to B, a diagonal step counting one."
  (max (abs (- (grog-col a) (grog-col b))) (abs (- (grog-row a) (grog-row b)))))

(defun grog-diagonal-p (a b) (and (/= (grog-col a) (grog-col b)) (/= (grog-row a) (grog-row b))))

(defun grog-within (s n)
  "The squares within N steps of S, S included."
  (let ((c (grog-col s)) (r (grog-row s)) (l nil))
    (loop for dc from (- n) to n
          do (loop for dr from (- n) to n
                   do (when (and (> (+ c dc) 0) (> (+ r dr) 0)) (push (grog-sq (+ c dc) (+ r dr)) l))))
    l))

(defun grog-line (a b)
  "The squares of a straight line from A to B, each a neighbour of the one before."
  (let* ((n (grog-distance a b)) (c0 (grog-col a)) (r0 (grog-row a)) (dc (- (grog-col b) c0)) (dr (- (grog-row b) r0)))
    (if (= n 0)
        (list a)
        (loop for i from 0 to n collect (grog-sq (+ c0 (round (* i dc) n)) (+ r0 (round (* i dr) n)))))))

;;; a binary heap of (cost . item), for the searches

(defstruct (grog-heap (:constructor make-grog-heap ())) (v (make-array 64)) (n 0))

(defun grog-heap-push (h cost item)
  (when (= (grog-heap-n h) (length (grog-heap-v h)))
    (let ((nv (make-array (* 2 (length (grog-heap-v h))))))
      (replace nv (grog-heap-v h))
      (setf (grog-heap-v h) nv)))
  (let ((v (grog-heap-v h)) (i (grog-heap-n h)))
    (setf (grog-heap-n h) (+ i 1))
    (loop while (> i 0)
          do (let ((p (floor (- i 1) 2)))
               (if (< cost (car (svref v p)))
                   (setf (svref v i) (svref v p) i p)
                   (return))))
    (setf (svref v i) (cons cost item))))

(defun grog-heap-pop (h)
  "The cheapest entry: (values cost item), or NIL when the heap is empty."
  (let ((v (grog-heap-v h)) (n (grog-heap-n h)))
    (when (> n 0)
      (let ((top (svref v 0)) (last (svref v (- n 1))) (i 0) (n (- n 1)))
        (setf (grog-heap-n h) n)
        (when (> n 0)
          (loop (let* ((l (+ (* 2 i) 1)) (r (+ l 1)) (m i) (mc (car last)))
                  (when (and (< l n) (< (car (svref v l)) mc)) (setq m l mc (car (svref v l))))
                  (when (and (< r n) (< (car (svref v r)) mc)) (setq m r))
                  (if (= m i)
                      (return)
                      (setf (svref v i) (svref v m) i m))))
          (setf (svref v i) last))
        (values (car top) (cdr top))))))

;;; ---- colours --------------------------------------------------------------------------------------------------

(defvar *grog-colours* (make-hash-table :test #'equal))

(defun grog-colour (x)
  "An RGB colour from \"#rrggbb\" (or a colour already)."
  (cond ((integerp x) x)
        ((null x) (rgb 128 128 128))
        (t (or (gethash x *grog-colours*)
               (setf (gethash x *grog-colours*)
                     (rgb (parse-integer x :start 1 :end 3 :radix 16) (parse-integer x :start 3 :end 5 :radix 16)
                          (parse-integer x :start 5 :end 7 :radix 16)))))))

;;; ---- terrain, roads and unit types ----------------------------------------------------------------------------
;;; A scenario changes or adds terrain with :TERRAIN, each entry merged over the stock one of that name (or over
;;; :CLEAR for a new name):
;;;   :name      what the info panel calls it
;;;   :colour    the ground colour; :ink a second colour its pattern uses; :pattern how it is drawn
;;;   :glyph     the character drawn on it in text (a string of one or two characters)
;;;   :move      cost to enter, by movement class (:foot :track :wheel); NIL for can't
;;;   :shift     column shift on the combat table for a defender here (negative helps the defender)
;;;   :open      T where armour gets its bonus attacking into it
;;;   :los       NIL if it blocks the view (woods, towns)
;;;   :stand     T where defenders told to retreat lose a step and stay instead (cities)
;;;   :stack     how many units may stack here, if not the scenario's
;;;   :impassable  T for water

(defparameter *grog-terrain*
  '((:clear :name "Clear" :colour "#9cbf68" :ink "#7fa452" :pattern :grass :glyph " "
     :move (:foot 1 :track 1 :wheel 1) :shift 0 :open t :los t)
    (:fields :name "Fields" :colour "#b4c46e" :ink "#98ab58" :pattern :fields :glyph ":"
     :move (:foot 1 :track 1 :wheel 2) :shift 0 :open t :los t)
    (:woods :name "Woods" :colour "#4e7a34" :ink "#2f5420" :pattern :trees :glyph "♣"
     :move (:foot 2 :track 3 :wheel 4) :shift -1 :open nil :los nil)
    (:forest :name "Forest" :colour "#2f5a26" :ink "#1b3a16" :pattern :pines :glyph "♠"
     :move (:foot 2 :track 4 :wheel nil) :shift -1 :open nil :los nil)
    (:hills :name "Hills" :colour "#b9a66a" :ink "#8a7446" :pattern :hills :glyph "^"
     :move (:foot 2 :track 2 :wheel 3) :shift -1 :open nil :los t)
    (:rough :name "Rough" :colour "#a89a72" :ink "#6e6248" :pattern :rough :glyph "%"
     :move (:foot 2 :track 3 :wheel nil) :shift -1 :open nil :los t)
    (:marsh :name "Marsh" :colour "#7fa07a" :ink "#4a7a9a" :pattern :marsh :glyph "≈"
     :move (:foot 3 :track nil :wheel nil) :shift 0 :open nil :los t)
    (:town :name "Town" :colour "#b8b098" :ink "#8a3a2a" :pattern :town :glyph "▪"
     :move (:foot 1 :track 1 :wheel 1) :shift -1 :open nil :los nil)
    (:city :name "City" :colour "#a09a8c" :ink "#6a5a52" :pattern :town :glyph "■"
     :move (:foot 1 :track 2 :wheel 1) :shift -2 :open nil :los nil :stand t)
    (:water :name "Water" :colour "#3a6aa8" :ink "#6a9ad0" :pattern :water :glyph "~"
     :move nil :shift 0 :open nil :los t :impassable t))
  "The stock terrain.")

(defparameter *grog-legend*
  '((#\. . :clear) (#\, . :clear) (#\: . :fields) (#\f . :woods) (#\F . :forest) (#\h . :hills) (#\r . :rough)
    (#\m . :marsh) (#\t . :town) (#\C . :city) (#\~ . :water) (#\Space . nil))
  "Map characters -> terrain (NIL: off the map).  A scenario adds its own with :LEGEND.")

;;; Edges: a scenario's :EDGES lists walls and fences along the sides of squares, each (kind square side...), the
;;; sides :n :e :s :w; for example (:wall "1306" :n :w).  The engine only records them: GROG-ACROSS-P says whether
;;; a step or an attack from one square to its neighbour crosses one, for a scenario's hooks to give it a meaning
;;; (a column in combat, a point to climb).  The window draws them.
(defparameter *grog-edge-types*
  '((:wall :name "Stone wall" :colour "#d4ccb8" :edge "#5a544a")
    (:fence :name "Fence" :colour "#9a7448" :edge "#4a3420")))

(defparameter *grog-road-types*
  '((:road :name "Road" :colour "#d8c8a0" :edge "#4a3a28" :width 2 :cost (:foot 0.5 :track 0.5 :wheel 0.5))
    (:trail :name "Trail" :colour "#c8b088" :edge "#6a5438" :width 1 :cost (:foot 1 :track 1 :wheel 1))))

;;; Unit types: :symbol (the NATO symbol on the counter), :picture (what it shows in the :pictures style, if not the
;;; picture of its symbol: :infantry :horse :artillery :armor :mech :recon :antitank :engineer :hq, and for other
;;; ages and worlds :archer :hero :wizard :troll :wyvern :undead :sheep), :move (movement class: :foot :track
;;; :wheel, or :fly, which crosses anything), :zoc (NIL: no zone of control),
;;; :support (fires into fights within its range instead of attacking), :armor (gains a column attacking into open
;;; ground), :at (cancels that), :spot (how far it sees), :stack (how much of the stacking limit it takes), :fate
;;; (what the log says when it is lost).  A scenario adds or changes types with :UNIT-TYPES.
(defparameter *grog-unit-types*
  '((:infantry :name "Infantry" :symbol :infantry :move :foot)
    (:mountain :name "Mountain infantry" :symbol :infantry :move :foot)
    (:motorized :name "Motorized infantry" :symbol :mech :move :wheel)
    (:mech :name "Mechanized infantry" :symbol :mech :move :track)
    (:armor :name "Armour" :symbol :armor :move :track :armor t)
    (:antitank :name "Anti-tank" :symbol :antitank :move :wheel :at t)
    (:recon :name "Reconnaissance" :symbol :recon :move :wheel :spot 3)
    (:cavalry :name "Cavalry" :symbol :horse :move :track :spot 3 :armor t)
    (:engineer :name "Engineers" :symbol :engineer :move :foot)
    (:artillery :name "Artillery" :symbol :artillery :move :wheel :zoc nil :support t)
    (:hq :name "Headquarters" :symbol :hq :move :wheel :zoc nil :stack 0)))

(defun grog-merge-plist (base over)
  "OVER's properties, then BASE's that OVER doesn't have."
  (let ((out (copy-list over)))
    (loop for (k v) on base by #'cddr
          do (unless (%grog-has-key-p over k) (setq out (append out (list k v)))))
    out))

(defun %grog-has-key-p (plist key)
  (loop for k in plist by #'cddr thereis (eq k key)))

(defun grog-merge-table (stock changes default)
  "STOCK (an alist of id -> plist) with each entry of CHANGES merged over the stock one of that id (or DEFAULT's)."
  (let ((out (copy-list stock)))
    (dolist (c changes out)
      (let ((base (cdr (or (assoc (car c) out) (assoc default stock)))))
        (setq out (cons (cons (car c) (grog-merge-plist base (cdr c))) (remove (car c) out :key #'car)))))))

;;; ---- scenarios ------------------------------------------------------------------------------------------------
;;; A scenario's :HOOKS is a plist of functions, all optional:
;;;   :on-turn (e side)                    at the start of a player turn, after reinforcements
;;;   :on-end-turn (e)                     after every side has played
;;;   :on-eliminate (e unit square)        a unit is destroyed
;;;   :on-move (e unit path)               a unit has moved
;;;   :combat-shifts (e target attackers guns)  -> a list of (columns . reason)
;;;   :attack-strength (e target attackers guns att) -> the attack strength
;;;   :can-attack (e unit), :can-support (e unit)  NIL to forbid it now
;;;   :enter-cost (e unit from to cost)    -> the cost (the unit may be NIL: the computer measuring distances)
;;;   :victory (e)                         -> (values winning-side text)
;;;   :ai-score (ai unit square score)     -> the computer player's score for a square, adjusted
;;;   :turn-name (turn)                    -> (values date time)
;;;   :unit-notes (e unit)                 -> lines the info panel adds about a unit (ammunition left...)
;;;   :spot (e unit)                       -> how far the unit sees now (by default its :spot; less at night...)

;;; A scenario's :SIDES is a list of plists, one a side:
;;;   :id        a keyword (:br)                  :name, :adj  "British", "British"
;;;   :colour    the background of its counters   :ink  the colour of the symbols and numbers on them
;;;   :posture   :attack or :defend, for the computer player
;;;   :about     what the side is trying to do
;;; Every counter of a side has its colours, so the two sides are told apart at a glance.

(defstruct grog-scenario
  id title subtitle intro sides order (turns 10) (stack 2) fog (defensive-fire 2) (step-vp 0)
  legend terrain map roads labels objectives supply unit-types units help hooks (crt nil) (style :nato) edges)

(defvar *grog-scenarios* nil "Scenarios, in the order they were defined.")

(defun grog-register-scenario (s)
  (setq *grog-scenarios* (append (remove (grog-scenario-id s) *grog-scenarios* :key #'grog-scenario-id) (list s)))
  (grog-scenario-id s))

(defmacro define-grognard-scenario (name &rest options)
  "Define a scenario named NAME (a symbol) from the keyword OPTIONS of MAKE-GROG-SCENARIO."
  `(grog-register-scenario (make-grog-scenario :id ',name ,@options)))

(defun grog-find-scenario (id)
  (or (find id *grog-scenarios* :key #'grog-scenario-id)
      (find-if (lambda (s) (string-equal (string id) (symbol-name (grog-scenario-id s)))) *grog-scenarios*)))

;;; ---- the combat results table ---------------------------------------------------------------------------------
;;; Columns are odds (attack:defence, rounded down in the defender's favour), rows the roll of one die.
;;;   A1, A2  the attackers lose 1 or 2 steps   D1, D2  the defenders do   DR  the defenders retreat a square
;;;   D1R     both   EX  each side loses a step   DE, AE  eliminated   -  nothing happens

(defparameter *grog-crt*
  '(("1:2" "1:1" "1.5:1" "2:1" "3:1" "4:1" "5:1" "6:1")
    ("A2" "A1" "A1" "A1" "EX" "DR" "D1R" "D1R")
    ("A1" "A1" "A1" "EX" "DR" "D1R" "D1R" "D2R")
    ("A1" "A1" "-" "DR" "D1R" "D1R" "D2R" "D2R")
    ("A1" "-" "EX" "D1R" "D1R" "D2R" "D2R" "DE")
    ("-" "EX" "DR" "D1R" "D2R" "D2R" "DE" "DE")
    ("-" "DR" "D1R" "D2R" "D2R" "DE" "DE" "DE")))

(defun grog-ratio (column)
  "\"3:2\" or \"1.5:1\" -> 1.5."
  (let* ((p (position #\: column)) (a (read-from-string (subseq column 0 p))) (b (read-from-string (subseq column (+ p 1)))))
    (/ a b)))

(defun grog-parse-result (s)
  "A combat result (\"D1R\", \"EX\", \"AE\"...) as a plist: :a and :d (steps lost), :retreat (squares), :ae and :de
(eliminated), :text."
  (let ((r (list :text s :a 0 :d 0 :retreat 0 :ae nil :de nil)) (i 0) (n (length s)))
    (flet ((num () (let ((j i)) (loop while (and (< i n) (digit-char-p (char s i))) do (incf i))
                     (and (> i j) (parse-integer s :start j :end i)))))
      (cond ((member s '("-" "" "NE") :test #'string=))
            ((string= s "EX") (setf (getf r :a) 1 (getf r :d) 1))
            ((string= s "AE") (setf (getf r :ae) t))
            ((string= s "DE") (setf (getf r :de) t))
            (t (loop while (< i n)
                     do (let ((c (char s i)))
                          (incf i)
                          (case c
                            (#\A (setf (getf r :a) (or (num) 1)))
                            (#\D (setf (getf r :d) (or (num) 0)))
                            (#\R (setf (getf r :retreat) (or (num) 1)))
                            (t (error "Unknown combat result ~S" s))))))))
    r))

;;; ---- units ----------------------------------------------------------------------------------------------------
;;; A scenario lists its units in :UNITS, each a plist:
;;;   :id        a keyword, unique             :name  what the counter says (a few letters)
;;;   :long      the full name                 :side  which side it's on
;;;   :type      a unit type (:infantry ...)   :size  "II", "III", "X"... drawn over the symbol
;;;   :a :d :m   attack, defence, movement     :steps  how many losses it takes (2: full, then reduced)
;;;   :ra :rd    attack and defence with one step left (default: in proportion)
;;;   :range     for artillery, how far it supports a fight
;;;   :sq        where it starts ("0705"), or :arrive (a turn) and :at (a square or a list) for reinforcements
;;;   :vp        what destroying it is worth to the enemy
;;;   :release   the turn it may first move and attack
;;;   :posture   :attack or :defend for the computer player, or (:attack 6), from turn 6
;;;   :formation the division (or whatever) it belongs to

(defstruct grog-unit
  id name long side kind type spec size formation max-steps steps range max-mp
  square status arrive entry (mp 0) moved attacked fired dfired oos seen started)

(defun grog-get (u key &optional default)
  "KEY from the unit's own spec, else from its type, else DEFAULT."
  (let ((spec (grog-unit-spec u)))
    (if (%grog-has-key-p spec key)
        (getf spec key)
        (let ((ty (grog-unit-type u)))
          (if (%grog-has-key-p ty key) (getf ty key) default)))))

(defun grog-alive-p (u) (eq (grog-unit-status u) :map))
(defun grog-move-class (u) (grog-get u :move :foot))
(defun grog-attack-full (u) (getf (grog-unit-spec u) :a 0))

(defun %grog-value (u full reduced)
  (let ((steps (grog-unit-steps u)) (max (grog-unit-max-steps u)))
    (cond ((>= steps max) full)
          ((and (<= steps 1) reduced) reduced)
          ((<= full 0) 0)
          (t (max 1 (ceiling (* full steps) max))))))

(defun grog-attack (u) (%grog-value u (grog-attack-full u) (getf (grog-unit-spec u) :ra)))
(defun grog-defense (u) (%grog-value u (getf (grog-unit-spec u) :d 1) (getf (grog-unit-spec u) :rd)))
(defun grog-supports-p (u) (and (grog-get u :support) (> (grog-unit-range u) 0)))
(defun grog-zoc-p (u) (let ((z (getf (grog-unit-spec u) :zoc :none)))
                      (if (eq z :none) (and (grog-get u :zoc t) (> (grog-attack-full u) 0)) z)))
(defun grog-armor-p (u) (grog-get u :armor))
(defun grog-at-p (u) (grog-get u :at))
(defun grog-stack (u) (grog-get u :stack 1))
(defun grog-spot (u) (grog-get u :spot 2))

(defun grog-spot-in (e u)
  "How far U sees now: its :spot, or what the scenario's :spot hook says (night...)."
  (let ((hook (grog-hook e :spot))) (if hook (funcall hook e u) (grog-spot u))))

(defun grog-values (u)
  "What the counter's bottom line says: attack-defence-movement, with the range for units that fire from afar."
  (if (or (grog-supports-p u) (> (grog-unit-range u) 1))
      (format nil "~D(~D)-~D-~D" (grog-attack u) (grog-unit-range u) (grog-defense u) (grog-unit-max-mp u))
      (format nil "~D-~D-~D" (grog-attack u) (grog-defense u) (grog-unit-max-mp u))))

(defun grog-unit-type-name (u) (grog-get u :name ""))

;;; ---- the engine -----------------------------------------------------------------------------------------------

(defstruct grog-engine
  scenario cols rows terrain tdefs roads road-types objectives labels units unit-table types legend edges
  (turn 1) (active 0) (phase :move) control lost bonus log over winner result hit flags cache rng events)

(defun grog-hook (e key) (getf (grog-scenario-hooks (grog-engine-scenario e)) key))

(defun grog-squares (e spec)
  "Squares from a spec: :N :S :E :W (an edge), \"0705\", or a list of either."
  (cond ((null spec) nil)
        ((consp spec) (mapcan (lambda (x) (grog-squares e x)) spec))
        ((member spec '(:n :s :e :w))
         (let ((out nil))
           (maphash (lambda (s tr) (declare (ignore tr))
                      (when (case spec (:n (= (grog-row s) 1)) (:s (= (grog-row s) (grog-engine-rows e)))
                                       (:w (= (grog-col s) 1)) (:e (= (grog-col s) (grog-engine-cols e))))
                        (push s out)))
                    (grog-engine-terrain e))
           (sort out #'<)))
        (t (list (grog-parse spec)))))

(defun %grog-road-key (a b) (if (< a b) (+ (* a 10000) b) (+ (* b 10000) a)))

(defun grog-new-engine (scenario &key (random-state (make-random-state t)))
  "A new game of SCENARIO (a GROG-SCENARIO or its id), ready for the first side's first move."
  (let* ((sc (if (grog-scenario-p scenario) scenario (grog-find-scenario scenario)))
         (e (make-grog-engine :scenario sc :rng random-state :terrain (make-hash-table) :roads (make-hash-table)
                            :objectives (make-hash-table) :control (make-hash-table) :lost (make-hash-table)
                            :bonus (make-hash-table) :flags (make-hash-table :test #'equal)
                            :cache (make-hash-table :test #'equal) :unit-table (make-hash-table))))
    (unless sc (error "No Grognard scenario ~S" scenario))
    (setf (grog-engine-tdefs e) (grog-merge-table *grog-terrain* (grog-scenario-terrain sc) :clear)
          (grog-engine-road-types e) *grog-road-types*
          (grog-engine-types e) (grog-merge-table *grog-unit-types* (grog-scenario-unit-types sc) :infantry)
          (grog-engine-legend e) (append (grog-scenario-legend sc) *grog-legend*))
    ;; the map
    (let ((rows (grog-scenario-map sc)))
      (setf (grog-engine-rows e) (length rows) (grog-engine-cols e) (reduce #'max (mapcar #'length rows)))
      (loop for row in rows for r from 1
            do (loop for ch across row for c from 1
                     do (let ((l (assoc ch (grog-engine-legend e))))
                          (unless l (error "Map square ~A: no legend for ~S" (grog-square-name (grog-sq c r)) ch))
                          (when (cdr l)
                            (unless (assoc (cdr l) (grog-engine-tdefs e)) (error "Map: no terrain ~S" (cdr l)))
                            (setf (gethash (grog-sq c r) (grog-engine-terrain e)) (cdr l)))))))
    ;; roads: waypoints, the road running straight from each to the next
    (dolist (rd (grog-scenario-roads sc))
      (let* ((pts (mapcar #'grog-parse (cdr rd))) (path (list (car pts))))
        (dolist (p (cdr pts)) (setq path (append path (cdr (grog-line (car (last path)) p)))))
        (loop for (a b) on path while b do (setf (gethash (%grog-road-key a b) (grog-engine-roads e)) (car rd)))))
    ;; edges: walls and fences along the sides of squares
    (setf (grog-engine-edges e) (make-hash-table))
    (dolist (ed (grog-scenario-edges sc))
      (destructuring-bind (kind square &rest sides) ed
        (dolist (side sides) (push (cons kind side) (gethash (grog-parse square) (grog-engine-edges e))))))
    (setf (grog-engine-labels e) (mapcar (lambda (l) (cons (grog-parse (car l)) (cdr l))) (grog-scenario-labels sc)))
    (dolist (o (grog-scenario-objectives sc))
      (let ((s (grog-parse (car o))) (spec (cdr o)))
        (setf (gethash s (grog-engine-objectives e))
              (grog-merge-plist (list :vp 1 :name (or (cdr (assoc s (grog-engine-labels e))) (grog-square-name s))) spec))
        (when (getf spec :owner) (setf (gethash s (grog-engine-control e)) (getf spec :owner)))))
    ;; the units
    (dolist (spec (grog-scenario-units sc))
      (let* ((kind (getf spec :type :infantry))
             (u (make-grog-unit :id (getf spec :id) :name (getf spec :name (string-upcase (string (getf spec :id))))
                              :side (getf spec :side) :kind kind
                              :type (cdr (or (assoc kind (grog-engine-types e)) (assoc :infantry (grog-engine-types e))))
                              :spec spec :size (getf spec :size "") :formation (getf spec :formation "")
                              :max-steps (getf spec :steps 2) :steps (getf spec :steps 2)
                              :range (getf spec :range 0) :max-mp (getf spec :m 4))))
        (setf (grog-unit-long u) (getf spec :long (grog-unit-name u)))
        (if (getf spec :sq)
            (setf (grog-unit-square u) (grog-parse (getf spec :sq)) (grog-unit-status u) :map (grog-unit-arrive u) 0)
            (setf (grog-unit-status u) :pending (grog-unit-arrive u) (getf spec :arrive 1)
                  (grog-unit-entry u) (let ((at (getf spec :at))) (mapcar #'grog-parse (if (listp at) at (list at))))))
        (setf (grog-unit-mp u) (grog-unit-max-mp u) (gethash (grog-unit-id u) (grog-engine-unit-table e)) u)
        (push u (grog-engine-units e))))
    (setf (grog-engine-units e) (nreverse (grog-engine-units e)))
    (dolist (s (grog-side-ids e)) (setf (gethash s (grog-engine-lost e)) 0 (gethash s (grog-engine-bonus e)) 0))
    (grog-begin-player-turn e)
    e))

(defun grog-side-ids (e) (mapcar (lambda (s) (getf s :id)) (grog-scenario-sides (grog-engine-scenario e))))
(defun grog-order (e) (or (grog-scenario-order (grog-engine-scenario e)) (grog-side-ids e)))
(defun grog-side (e) "The side playing now." (nth (grog-engine-active e) (grog-order e)))
(defun grog-side-spec (e side) (find side (grog-scenario-sides (grog-engine-scenario e)) :key (lambda (s) (getf s :id))))
(defun grog-side-name (e side &optional (key :name)) (getf (grog-side-spec e side) key (string side)))
(defun grog-enemies (e side) (remove side (grog-side-ids e)))
(defun grog-enemy (e side) (car (grog-enemies e side)))
(defun grog-turns (e) (grog-scenario-turns (grog-engine-scenario e)))
(defun grog-unit (e id) (gethash id (grog-engine-unit-table e)))

(defun grog-changed (e) (clrhash (grog-engine-cache e)))

(defun grog-cached (e key fn)
  (multiple-value-bind (v found) (gethash key (grog-engine-cache e))
    (if found v (setf (gethash key (grog-engine-cache e)) (funcall fn)))))

(defun grog-say (e fmt &rest args)
  "Add a line to the game's log."
  (let ((text (apply #'format nil fmt args)))
    (push text (grog-engine-log e))
    (when (> (length (grog-engine-log e)) 300) (setf (grog-engine-log e) (subseq (grog-engine-log e) 0 200)))
    text))

(defun grog-event (e &rest event) (push event (grog-engine-events e)))

(defun grog-flag (e key &optional default) (gethash key (grog-engine-flags e) default))
(defun (setf grog-flag) (value e key) (setf (gethash key (grog-engine-flags e)) value))

(defun grog-alive (e &optional side)
  (remove-if-not (lambda (u) (and (grog-alive-p u) (or (null side) (eq (grog-unit-side u) side)))) (grog-engine-units e)))

(defun grog-at (e square &optional side)
  (remove-if-not (lambda (u) (and (grog-alive-p u) (eql (grog-unit-square u) square) (or (null side) (eq (grog-unit-side u) side))))
                 (grog-engine-units e)))

(defun grog-terrain-id (e square) (gethash square (grog-engine-terrain e)))
(defun grog-terrain (e square) (let ((id (grog-terrain-id e square))) (and id (cdr (assoc id (grog-engine-tdefs e))))))
(defun grog-on-map-p (e square) (and (grog-terrain-id e square) t))
(defun grog-road (e a b) (gethash (%grog-road-key a b) (grog-engine-roads e)))
(defun grog-has-road-p (e square) (some (lambda (n) (grog-road e square n)) (grog-neighbours square)))
(defun grog-objective (e square) (gethash square (grog-engine-objectives e)))

(defun grog-edges (e square)
  "The walls and fences along SQUARE's sides: a list of (kind . side)."
  (gethash square (grog-engine-edges e)))

(defun grog-across-p (e from to &optional kind)
  "Whether going from FROM to its neighbour TO crosses an edge (of KIND, if given): one along TO's side facing FROM,
or FROM's side facing TO.  A diagonal step faces two sides of each."
  (let ((dc (- (grog-col to) (grog-col from))) (dr (- (grog-row to) (grog-row from))))
    (flet ((faces (square sides)
             (some (lambda (ed) (and (or (null kind) (eq (car ed) kind)) (member (cdr ed) sides))) (grog-edges e square))))
      (or (faces to (append (cond ((> dc 0) '(:w)) ((< dc 0) '(:e))) (cond ((> dr 0) '(:n)) ((< dr 0) '(:s)))))
          (faces from (append (cond ((> dc 0) '(:e)) ((< dc 0) '(:w))) (cond ((> dr 0) '(:s)) ((< dr 0) '(:n)))))))))
(defun grog-control (e square) (gethash square (grog-engine-control e)))

(defun grog-place (e square)
  "A square's name: the objective or label there, or its number."
  (let ((o (grog-objective e square)))
    (cond (o (getf o :name))
          ((assoc square (grog-engine-labels e)) (cdr (assoc square (grog-engine-labels e))))
          (t (grog-square-name square)))))

(defun grog-date (e &optional (turn (grog-engine-turn e)))
  "(values date time) for TURN."
  (let ((fn (getf (grog-scenario-hooks (grog-engine-scenario e)) :turn-name)))
    (if fn (funcall fn turn) (values (format nil "Turn ~D" turn) ""))))

(defun grog-held-p (e u)
  "Waiting for the order to go (its :release turn has not come)."
  (let ((r (getf (grog-unit-spec u) :release))) (and r (< (grog-engine-turn e) r))))

(defun grog-moving-p (e) (eq (grog-engine-phase e) :move))

;;; ---- zones of control and stacking -----------------------------------------------------------------------------

(defun grog-zoc (e side)
  "Squares in the zone of control of SIDE's units (a hash table)."
  (grog-cached e (list :zoc side)
             (lambda ()
               (let ((z (make-hash-table)))
                 (dolist (u (grog-alive e side) z)
                   (when (grog-zoc-p u)
                     (dolist (n (grog-neighbours (grog-unit-square u)))
                       (let ((tr (grog-terrain e n)))
                         (when (and tr (not (getf tr :impassable))) (setf (gethash n z) t))))))))))

(defun grog-enemy-zoc (e side)
  (grog-cached e (list :ezoc side)
             (lambda ()
               (let ((z (make-hash-table)))
                 (dolist (en (grog-enemies e side) z)
                   (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k z) t)) (grog-zoc e en)))))))

(defun grog-enemy-squares (e side)
  (grog-cached e (list :esq side)
             (lambda ()
               (let ((h (make-hash-table)))
                 (dolist (u (grog-engine-units e) h)
                   (when (and (grog-alive-p u) (not (eq (grog-unit-side u) side))) (setf (gethash (grog-unit-square u) h) t)))))))

(defun grog-stack-at (e square)
  (let ((tr (grog-terrain e square))) (getf tr :stack (grog-scenario-stack (grog-engine-scenario e)))))

(defun grog-room-p (e square u)
  "Whether U can stop in SQ without breaking the stacking limit."
  (let ((n 0))
    (dolist (x (grog-at e square (grog-unit-side u))) (unless (eq x u) (incf n (grog-stack x))))
    (<= (+ n (grog-stack u)) (grog-stack-at e square))))

;;; ---- movement -------------------------------------------------------------------------------------------------

(defun grog-enter-cost (e u a b &optional (mclass (and u (grog-move-class u))))
  "Movement points for unit U (of MCLASS) to go from A into its neighbour B, or NIL if it can't.  A unit of class
:FLY goes anywhere on the map, water and mountains too, at 1 a square (1.5 diagonally), roads or no roads."
  (let ((tr (grog-terrain e b)))
    (when (and tr (or (eq mclass :fly) (not (getf tr :impassable))))
      (let* ((road (and (not (eq mclass :fly)) (grog-road e a b)))
             (c (and road (getf (getf (cdr (assoc road (grog-engine-road-types e))) :cost) mclass))))
        (when (eq mclass :fly) (setq c (if (grog-diagonal-p a b) 1.5 1)))
        (unless c
          (let ((m (getf tr :move)))
            (setq c (if (%grog-has-key-p m mclass) (getf m mclass) (getf m :foot)))
            (when (and c (grog-diagonal-p a b)) (setq c (* c 1.5)))))
        (let ((hook (grog-hook e :enter-cost)))
          (when (and c hook) (setq c (funcall hook e u a b c))))
        c))))

(defun grog-reachable (e u &optional (mp (grog-unit-mp u)))
  "Where U could end its move this phase: (values REACH PARENTS), REACH a hash table square -> (cost . parent)
for the squares it may stop in, PARENTS square -> the square it came from for every square it can get to."
  (let ((reach (make-hash-table)) (parent (make-hash-table)) (dist (make-hash-table)))
    (when (and (> mp 0) (grog-alive-p u))
      (let* ((start (grog-unit-square u)) (side (grog-unit-side u))
             (ez (grog-enemy-zoc e side)) (es (grog-enemy-squares e side))
             (friends (make-hash-table)) (fresh (and (not (grog-unit-moved u)) (>= mp (grog-unit-max-mp u))))
             (heap (make-grog-heap)))
        (dolist (x (grog-alive e side)) (unless (eq x u) (setf (gethash (grog-unit-square x) friends) t)))
        (flet ((in-ez (s) (and (gethash s ez) (not (gethash s friends)))))
          (setf (gethash start dist) 0 (gethash start parent) nil)
          (grog-heap-push heap 0 start)
          (loop (multiple-value-bind (cost s) (grog-heap-pop heap)
                  (unless cost (return))
                  (when (and (<= cost (gethash s dist)) (or (= s start) (not (in-ez s))))
                    (dolist (n (grog-neighbours s))
                      (when (and (grog-on-map-p e n) (not (gethash n es)) (not (and (in-ez s) (in-ez n))))
                        (let ((c (grog-enter-cost e u s n)))
                          (when c
                            (let ((nc (+ cost c)))
                              (when (and (> nc (+ mp 1/1000)) (= s start) fresh) (setq nc mp)) ; one square, always
                              (when (and (<= nc (+ mp 1/1000)) (< nc (gethash n dist 100000)))
                                (setf (gethash n dist) nc (gethash n parent) s)
                                (grog-heap-push heap nc n))))))))))
          (maphash (lambda (s c) (unless (or (= s start) (not (grog-room-p e s u)))
                                   (setf (gethash s reach) (cons c (gethash s parent)))))
                   dist))))
    (values reach parent)))

(defun grog-path (parents dest)
  "The squares from the start to DEST, following PARENTS."
  (let ((p (list dest)))
    (loop while (gethash (car p) parents) do (push (gethash (car p) parents) p))
    p))

(defun grog-take (e square side)
  (let ((o (grog-objective e square)))
    (when (and o (not (eq (grog-control e square) side)))
      (setf (gethash square (grog-engine-control e)) side)
      (grog-say e "The ~A take ~A." (grog-side-name e side) (getf o :name))
      (grog-event e :capture square side))))

(defun grog-move (e u dest)
  "Move U to DEST.  Returns its path, or NIL if it can't go there."
  (multiple-value-bind (reach parents) (grog-reachable e u)
    (let ((r (gethash dest reach)))
      (when r
        (let ((path (grog-path parents dest)))
          (unless (grog-unit-started u) (setf (grog-unit-started u) (grog-unit-square u)))
          (setf (grog-unit-square u) dest (grog-unit-mp u) (max 0 (- (grog-unit-mp u) (car r))) (grog-unit-moved u) t)
          (grog-changed e)
          (when (and (gethash dest (grog-enemy-zoc e (grog-unit-side u))) (= 1 (length (grog-at e dest (grog-unit-side u)))))
            (setf (grog-unit-mp u) 0))
          (dolist (s (cdr path)) (grog-take e s (grog-unit-side u)))
          (grog-event e :move (grog-unit-id u) path)
          (let ((hook (grog-hook e :on-move))) (when hook (funcall hook e u path)))
          path)))))

;;; ---- supply ---------------------------------------------------------------------------------------------------

(defun grog-supplied (e side)
  "The squares SIDE can trace supply to (a hash table), or :ALL in a scenario without supply."
  (grog-cached e (list :supply side)
             (lambda ()
               (let* ((cfg (getf (grog-scenario-supply (grog-engine-scenario e)) side))
                      (sources (remove-if-not (lambda (s) (grog-on-map-p e s)) (grog-squares e (getf cfg :from))))
                      (range (getf cfg :range 8)))
                 (if (null sources)
                     :all
                     (let ((ez (grog-enemy-zoc e side)) (es (grog-enemy-squares e side)) (friends (make-hash-table))
                           (dist (make-hash-table)) (heap (make-grog-heap)))
                       (dolist (u (grog-alive e side)) (setf (gethash (grog-unit-square u) friends) t))
                       (flet ((ok (s) (and (not (gethash s es)) (or (not (gethash s ez)) (gethash s friends)))))
                         (dolist (s sources) (when (ok s) (setf (gethash s dist) 0) (grog-heap-push heap 0 s)))
                         (loop (multiple-value-bind (cost s) (grog-heap-pop heap)
                                 (unless cost (return))
                                 (when (<= cost (gethash s dist))
                                   (dolist (n (grog-neighbours s))
                                     (let ((tr (grog-terrain e n)))
                                       (when (and tr (not (getf tr :impassable)) (ok n))
                                         (let ((nc (+ cost (if (grog-road e s n) 1/2 1))))
                                           (when (and (<= nc range) (< nc (gethash n dist 100000)))
                                             (setf (gethash n dist) nc)
                                             (grog-heap-push heap nc n))))))))))
                       dist))))))

(defun grog-supplied-p (e side square) (let ((s (grog-supplied e side))) (or (eq s :all) (and (gethash square s) t))))

;;; ---- the sequence of play -------------------------------------------------------------------------------------

(defun grog-begin-player-turn (e)
  (let ((side (grog-side e)))
    (setf (grog-engine-phase e) :move (grog-engine-hit e) nil)
    (grog-arrivals e side)
    (let ((hook (grog-hook e :on-turn))) (when hook (funcall hook e side)))
    (dolist (u (grog-alive e side))
      (setf (grog-unit-oos u) (and (not (grog-supplied-p e side (grog-unit-square u))) (grog-get u :supply t))
            (grog-unit-mp u) (if (grog-unit-oos u) (/ (grog-unit-max-mp u) 2) (grog-unit-max-mp u))
            (grog-unit-moved u) nil (grog-unit-attacked u) nil (grog-unit-fired u) nil (grog-unit-started u) nil)
      (when (grog-held-p e u) (setf (grog-unit-mp u) 0 (grog-unit-attacked u) t (grog-unit-fired u) t)))
    (dolist (u (grog-alive e))
      (setf (grog-unit-dfired u) nil)
      (unless (eq (grog-unit-side u) side) (setf (grog-unit-seen u) nil)))
    (grog-changed e)
    (grog-say e "Turn ~D: ~A." (grog-engine-turn e) (grog-side-name e side))
    (let ((oos (count-if #'grog-unit-oos (grog-alive e side))))
      (when (> oos 0) (grog-say e "~D ~A unit~A out of supply." oos (grog-side-name e side :adj)
                              (if (= oos 1) " is" "s are"))))
    (grog-event e :turn side)))

(defun grog-arrivals (e side)
  (dolist (u (grog-engine-units e))
    (when (and (eq (grog-unit-side u) side) (eq (grog-unit-status u) :pending) (<= (grog-unit-arrive u) (grog-engine-turn e)))
      (let ((spots (copy-list (grog-unit-entry u))) (es (grog-enemy-squares e side)))
        (dolist (s (grog-unit-entry u))
          (dolist (n (grog-neighbours s)) (unless (member n spots) (setq spots (append spots (list n))))))
        (let ((spot (find-if (lambda (s) (let ((tr (grog-terrain e s)))
                                           (and tr (not (getf tr :impassable)) (not (gethash s es)) (grog-room-p e s u))))
                             spots)))
          (if spot
              (progn (setf (grog-unit-square u) spot (grog-unit-status u) :map)
                     (grog-changed e)
                     (grog-take e spot side)
                     (grog-say e "~A arrives at ~A." (grog-unit-long u) (grog-place e spot))
                     (grog-event e :arrive (grog-unit-id u)))
              (when (grog-unit-entry u) (grog-say e "~A is delayed." (grog-unit-long u)))))))))

(defun grog-end-phase (e)
  "The side playing is done with this phase: movement -> combat -> the next side (and turn)."
  (unless (grog-engine-over e)
    (if (eq (grog-engine-phase e) :move)
        (progn (setf (grog-engine-phase e) :combat (grog-engine-hit e) nil)
               (grog-event e :phase :combat))
        (progn
          (incf (grog-engine-active e))
          (when (>= (grog-engine-active e) (length (grog-order e)))
            (setf (grog-engine-active e) 0)
            (grog-end-turn e))
          (unless (grog-engine-over e) (grog-begin-player-turn e))))))

(defun grog-end-turn (e)
  (let ((hook (grog-hook e :on-end-turn))) (when hook (funcall hook e)))
  (unless (grog-engine-over e)
    (if (>= (grog-engine-turn e) (grog-turns e))
        (grog-finish e)
        (incf (grog-engine-turn e)))))

;;; ---- combat ---------------------------------------------------------------------------------------------------

(defun grog-can-attack-p (e u)
  (and (grog-alive-p u) (eq (grog-unit-side u) (grog-side e)) (not (grog-unit-attacked u)) (not (grog-supports-p u))
       (> (grog-attack u) 0)
       (let ((hook (grog-hook e :can-attack))) (or (null hook) (funcall hook e u)))))

(defun grog-attackers-for (e target)
  "The units of the side playing that could attack TARGET: those next to it."
  (let ((out nil))
    (dolist (n (grog-neighbours target) (nreverse out))
      (dolist (u (grog-at e n (grog-side e))) (when (grog-can-attack-p e u) (push u out))))))

(defun grog-can-support-p (e u)
  (let ((hook (grog-hook e :can-support))) (or (null hook) (funcall hook e u))))

(defun grog-supporters-for (e target)
  "The artillery (and other supporting units) of the side playing in range of TARGET."
  (remove-if-not (lambda (u) (and (grog-supports-p u) (not (grog-unit-fired u)) (not (grog-unit-attacked u))
                                  (<= (grog-distance (grog-unit-square u) target) (grog-unit-range u)) (grog-can-support-p e u)))
                 (grog-alive e (grog-side e))))

(defun grog-targets (e &optional (viewer (grog-side e)))
  "The enemy squares the side playing could attack now: those where VIEWER (by default the side playing; NIL for
anyone) can see an enemy unit."
  (when (eq (grog-engine-phase e) :combat)
    (let ((out nil))
      (maphash (lambda (s v) (declare (ignore v))
                 (unless (or (member s (grog-engine-hit e))
                             (and viewer (notany (lambda (u) (grog-sees-p e viewer u)) (grog-at e s))))
                   (when (or (grog-attackers-for e s) (grog-supporters-for e s)) (push s out))))
               (grog-enemy-squares e (grog-side e)))
      (sort out #'<))))

(defun grog-crt (e) (or (grog-scenario-crt (grog-engine-scenario e)) *grog-crt*))
(defun grog-columns (e) (car (grog-crt e)))

(defun grog-column (e att dfn)
  "The odds column for ATT against DFN (rounded in the defender's favour), or -1 below the first."
  (let ((r (/ att (max 1 dfn))) (col -1))
    (loop for c in (grog-columns e) for i from 0 do (when (>= r (grog-ratio c)) (setq col i)))
    col))

(defun grog-backing (e target)
  "The defender's supporting units that add their strength against an assault on TARGET: up to the scenario's
DEFENSIVE-FIRE of them in range that haven't fired in defence this turn, the strongest first."
  (let ((n (grog-scenario-defensive-fire (grog-engine-scenario e))))
    (when (and n (> n 0))
      (let ((guns (remove-if-not (lambda (u) (and (not (eq (grog-unit-side u) (grog-side e))) (grog-supports-p u)
                                                  (not (grog-unit-dfired u))
                                                  (<= (grog-distance (grog-unit-square u) target) (grog-unit-range u))
                                                  (grog-can-support-p e u)))
                                 (grog-alive e))))
        (setq guns (sort guns (lambda (a b) (or (> (grog-attack a) (grog-attack b))
                                                (and (= (grog-attack a) (grog-attack b))
                                                     (string< (string (grog-unit-id a)) (string (grog-unit-id b))))))))
        (subseq guns 0 (min n (length guns)))))))

(defun grog-odds (e target attackers &optional guns)
  "The odds of an attack: a plist :att :dfn :col :shifts (a list of (columns . reason)) :final :label :bombard
:backing."
  (let* ((defenders (remove (grog-side e) (grog-at e target) :key #'grog-unit-side))
         (att 0) (shifts nil))
    (dolist (u attackers) (incf att (if (grog-unit-oos u) (/ (grog-attack u) 2) (grog-attack u))))
    (dolist (u guns) (incf att (if (grog-unit-oos u) (/ (grog-attack u) 2) (grog-attack u))))
    (let ((hook (grog-hook e :attack-strength)))
      (when (and hook defenders) (setq att (funcall hook e target attackers guns att))))
    (setq att (floor att))
    (let* ((backing (and attackers (grog-backing e target)))
           (dfn (floor (+ (reduce #'+ (mapcar #'grog-defense defenders))
                          (reduce #'+ (mapcar (lambda (u) (if (grog-unit-oos u) (/ (grog-attack u) 2) (grog-attack u))) backing)))))
           (tr (grog-terrain e target)) (o (grog-objective e target)))
      (when (and tr (/= 0 (getf tr :shift 0))) (push (cons (getf tr :shift) (getf tr :name)) shifts))
      (when (and o (getf o :shift)) (push (cons (getf o :shift) (getf o :works "defences")) shifts))
      (when (and attackers (getf tr :open) (some #'grog-armor-p attackers)
                 (notany (lambda (u) (or (grog-at-p u) (grog-armor-p u))) defenders))
        (push (cons 1 "armour") shifts))
      (setq shifts (nreverse shifts))
      (let ((hook (grog-hook e :combat-shifts)))
        (when hook (setq shifts (append shifts (funcall hook e target attackers guns)))))
      (let* ((col (grog-column e att dfn)) (ncols (length (grog-columns e)))
             (final (if (>= col 0) (max 0 (min (- ncols 1) (+ col (reduce #'+ (mapcar #'car shifts))))) -1)))
        (list :att att :dfn (max 1 dfn) :col col :shifts shifts :final final :bombard (null attackers)
              :backing backing :label (if (>= final 0) (nth final (grog-columns e)) "too low"))))))

(defun grog-outcomes (e final)
  "The results the die could give on column FINAL, as plists."
  (mapcar (lambda (row) (grog-parse-result (nth final row))) (cdr (grog-crt e))))

(defstruct grog-fight target odds roll result (alost 0) (dlost 0) retreats vacated advance stood)

(defun grog-resolve (e target attackers &optional guns roll)
  "Fight it out at TARGET.  Returns a GROG-FIGHT."
  (let* ((o (grog-odds e target attackers guns))
         (defenders (remove (grog-side e) (grog-at e target) :key #'grog-unit-side))
         (f (make-grog-fight :target target :odds o)))
    (dolist (u (append attackers defenders)) (setf (grog-unit-seen u) t))
    (dolist (u attackers) (setf (grog-unit-attacked u) t))
    (dolist (u guns) (setf (grog-unit-fired u) t))
    (dolist (u (getf o :backing)) (setf (grog-unit-dfired u) t))
    (push target (grog-engine-hit e))
    (if (or (< (getf o :final) 0) (null defenders))
        (progn (setf (grog-fight-roll f) 0 (grog-fight-result f) (grog-parse-result "-"))
               (grog-say e "~A at ~A: the odds are too low." (if attackers "Attack" "Barrage") (grog-place e target)))
        (let* ((roll (or roll (+ 1 (random 6 (grog-engine-rng e)))))
               (res (copy-list (grog-parse-result (nth (getf o :final) (nth roll (grog-crt e)))))))
          (when (getf o :bombard) (setf (getf res :a) 0 (getf res :ae) nil))   ; artillery alone can't lose
          (setf (grog-fight-roll f) roll (grog-fight-result f) res)
          (setf (grog-fight-dlost f)
                (grog-take-losses e defenders (if (getf res :de) (reduce #'+ (mapcar #'grog-unit-steps defenders)) (getf res :d))))
          (when attackers
            (setf (grog-fight-alost f)
                  (grog-take-losses e attackers (if (getf res :ae) (reduce #'+ (mapcar #'grog-unit-steps attackers)) (getf res :a)))))
          (let ((tr (grog-terrain e target)) (obj (grog-objective e target)))
            (when (and (> (getf res :retreat) 0) (or (getf tr :stand) (getf obj :stand)))
              ;; a city (or a fortress) is held, not given up: a step instead
              (incf (grog-fight-dlost f) (grog-take-losses e defenders 1))
              (setf (grog-fight-stood f) t (getf res :retreat) 0)))
          (when (> (getf res :retreat) 0)
            (let ((from (mapcar #'grog-unit-square (remove-if-not #'grog-alive-p (append attackers guns)))) (stuck nil))
              (dolist (u (remove-if-not #'grog-alive-p defenders))
                (let ((path (grog-retreat e u (getf res :retreat) from)))
                  (push (cons (grog-unit-id u) path) (grog-fight-retreats f))
                  (unless path (push u stuck))))
              (when stuck
                (incf (grog-fight-dlost f) (grog-take-losses e stuck 1))
                (grog-say e "Cut off, they stand and fight."))))
          (grog-changed e)
          (grog-say e "~A at ~A: ~A, rolled ~D: ~A." (if (getf o :bombard) "Barrage" "Attack") (grog-place e target)
                  (getf o :label) roll (getf res :text))
          (when (or (> (grog-fight-dlost f) 0) (> (grog-fight-alost f) 0))
            (grog-say e "~A lose ~D step~:P, ~A ~D." (grog-side-name e (grog-unit-side (car defenders))) (grog-fight-dlost f)
                    (grog-side-name e (grog-side e)) (grog-fight-alost f)))))
    (setf (grog-fight-vacated f) (null (grog-at e target))
          (grog-fight-advance f) (and (grog-fight-vacated f) (remove-if-not #'grog-alive-p attackers)))
    (grog-event e :combat target f)
    f))

(defun grog-take-losses (e units n)
  "Take N steps from UNITS, the strongest first.  Returns the steps taken."
  (let ((taken 0))
    (dotimes (i n)
      (let ((live (remove-if-not #'grog-alive-p units)))
        (unless live (return))
        (let ((u (car (sort (copy-list live)
                            (lambda (a b) (or (> (grog-unit-steps a) (grog-unit-steps b))
                                              (and (= (grog-unit-steps a) (grog-unit-steps b))
                                                   (> (+ (grog-attack a) (grog-defense a)) (+ (grog-attack b) (grog-defense b))))))))))
          (decf (grog-unit-steps u))
          (incf taken)
          (incf (gethash (grog-unit-side u) (grog-engine-lost e)))
          (when (<= (grog-unit-steps u) 0) (grog-eliminate e u)))))
    (when (> taken 0) (grog-changed e))
    taken))

(defun grog-eliminate (e u)
  (let ((where (grog-unit-square u)))
    (setf (grog-unit-status u) :dead)
    (let ((vp (getf (grog-unit-spec u) :vp)))
      (when vp (dolist (en (grog-enemies e (grog-unit-side u))) (incf (gethash en (grog-engine-bonus e)) vp))))
    (grog-event e :die (grog-unit-id u) where)
    (grog-say e "~A ~A." (grog-unit-long u) (grog-get u :fate "is destroyed"))
    (setf (grog-unit-square u) nil)
    (grog-changed e)
    (let ((hook (grog-hook e :on-eliminate))) (when hook (funcall hook e u where)))))

(defun grog-retreat-square (e u from from-squares avoid)
  (let ((ez (grog-enemy-zoc e (grog-unit-side u))) (es (grog-enemy-squares e (grog-unit-side u))) (best nil) (best-score nil))
    (dolist (n (grog-neighbours from) best)
      (when (and (not (member n avoid)) (not (gethash n es)) (grog-enter-cost e u from n)
                 (or (not (gethash n ez)) (grog-at e n (grog-unit-side u))) (grog-room-p e n u))
        (let ((score (+ (* 10 (if from-squares (reduce #'min (mapcar (lambda (f) (grog-distance n f)) from-squares)) 3))
                        (* -3 (getf (grog-terrain e n) :shift 0))
                        (if (grog-supplied-p e (grog-unit-side u) n) 2 0)
                        (random 1.0 (grog-engine-rng e)))))
          (when (or (null best-score) (> score best-score)) (setq best n best-score score)))))))

(defun grog-retreat (e u n from-squares)
  "Retreat U N squares away from FROM-SQUARES.  Returns its path, or NIL if it couldn't (and stays put)."
  (let ((path (list (grog-unit-square u))))
    (dotimes (i n)
      (let ((s (grog-retreat-square e u (car (last path)) from-squares path)))
        (unless s (return-from grog-retreat nil))
        (setq path (append path (list s)))))
    (setf (grog-unit-square u) (car (last path)))
    (grog-changed e)
    (grog-event e :retreat (grog-unit-id u) path)
    path))

(defun grog-advance (e units target)
  "UNITS that won a fight move into the square they took, and officers (units that don't count for stacking) left
behind with no one else go with them.  Returns those that moved."
  (let ((moved nil) (froms nil))
    (flet ((go-in (u from)
             (setf (grog-unit-square u) target)
             (grog-changed e)
             (push u moved)
             (grog-event e :move (grog-unit-id u) (list from target))))
      (dolist (u units)
        (when (and (grog-alive-p u) (grog-room-p e target u) (= 1 (grog-distance (grog-unit-square u) target))
                   (null (remove (grog-unit-side u) (grog-at e target) :key #'grog-unit-side)))
          (pushnew (grog-unit-square u) froms)
          (go-in u (grog-unit-square u))))
      (when moved
        (dolist (from froms)
          (let ((left (grog-at e from (grog-unit-side (car moved)))))
            (when (and left (every (lambda (x) (zerop (grog-stack x))) left))
              (dolist (o left) (go-in o from)))))))
    (when moved (grog-take e target (grog-unit-side (car moved))))
    (nreverse moved)))

;;; ---- the score ------------------------------------------------------------------------------------------------

(defun grog-vp (e side)
  "Victory points: objectives held (that SIDE scores), the enemy's lost steps (at the scenario's STEP-VP each) and
the bonus (units destroyed that were worth points)."
  (let ((n 0) (per (grog-scenario-step-vp (grog-engine-scenario e))))
    (maphash (lambda (s o) (when (and (eq (grog-control e s) side) (eq (getf o :for side) side)) (incf n (getf o :vp 1))))
             (grog-engine-objectives e))
    (when (consp per) (setq per (getf per side 0)))
    (dolist (en (grog-enemies e side)) (incf n (* per (gethash en (grog-engine-lost e) 0))))
    (+ n (gethash side (grog-engine-bonus e) 0))))

(defun grog-finish (e &optional winner text)
  "The game is over."
  (setf (grog-engine-over e) t)
  (unless text
    (let ((fn (grog-hook e :victory)))
      (if fn
          (multiple-value-setq (winner text) (funcall fn e))
          (let* ((a (first (grog-side-ids e))) (b (second (grog-side-ids e))) (va (grog-vp e a)) (vb (grog-vp e b)))
            (if (= va vb)
                (setq winner nil text (format nil "A draw, ~D to ~D." va vb))
                (setq winner (if (> va vb) a b)
                      text (format nil "~A ~A victory, ~D VP to ~D." (grog-side-name e winner :adj)
                                   (if (>= (abs (- va vb)) 10) "decisive" "marginal") (max va vb) (min va vb))))))))
  (setf (grog-engine-winner e) winner (grog-engine-result e) text)
  (grog-say e "~A" text)
  (grog-event e :over winner))

;;; ---- what's seen ----------------------------------------------------------------------------------------------

(defun grog-visible (e viewer)
  "The units VIEWER's side can see (a hash table of units), or :ALL without fog of war."
  (if (or (not (grog-scenario-fog (grog-engine-scenario e))) (null viewer))
      :all
      (grog-cached e (list :visible viewer)
                 (lambda ()
                   (let ((out (make-hash-table)) (mine (grog-alive e viewer)))
                     (dolist (u mine) (setf (gethash u out) t))
                     (dolist (u (grog-alive e) out)
                       (unless (eq (grog-unit-side u) viewer)
                         (if (grog-unit-seen u)
                             (setf (gethash u out) t)
                             (let ((los (getf (grog-terrain e (grog-unit-square u)) :los t)))
                               (dolist (v mine)
                                 (let ((d (grog-distance (grog-unit-square u) (grog-unit-square v))))
                                   (when (or (<= d 1) (and los (<= d (grog-spot-in e v))))
                                     (setf (gethash u out) t)
                                     (return)))))))))))))

(defun grog-sees-p (e viewer u) (let ((v (grog-visible e viewer))) (or (eq v :all) (gethash u v))))

;;; ---- the computer player --------------------------------------------------------------------------------------
;;; It plays by the same rules and through the same calls as a person, one action at a time, so the screen can show
;;; each move: GROG-AI-NEXT-ACTION returns (:move unit square), (:attack square attackers guns) or (:end).  It sees
;;; only what its side can see, remembering where it last saw each enemy unit.
;;;
;;; Moving, it scores every square each unit can reach: closeness to what it wants (objectives to take or hold),
;;; the terrain, supply, how much enemy strength could reach it, and what it could attack from there.  A side's
;;; posture, :attack or :defend, sets how much each matters.  Fighting, it weighs every attack it could make by its
;;; expected result on the combat table and makes the best one; then it looks again.  SKILL runs from 0 (careless)
;;; to 2 (careful): lower skill adds noise to its judgement and makes it settle for worse odds.

(defstruct grog-ai
  engine side (skill 1.0) posture memory key done fields threat enemy-at goals assign reserved supplied (turns-left 0)
  (rng (make-random-state t)))

(defun grog-make-ai (e side &key (skill 1.0) (random-state (make-random-state t)))
  (let ((ai (make-grog-ai :engine e :side side :skill skill :rng random-state :memory (make-hash-table)
                        :posture (getf (grog-side-spec e side) :posture :attack))))
    (dolist (u (grog-alive e)) (unless (eq (grog-unit-side u) side) (setf (gethash u (grog-ai-memory ai)) (grog-unit-square u))))
    ai))

(defun grog-ai-posture-of (ai u)
  "The unit's posture: its own (:posture in its spec; (:attack 6) means from turn 6), or its side's."
  (let ((p (getf (grog-unit-spec u) :posture)))
    (when (consp p) (setq p (and (>= (grog-engine-turn (grog-ai-engine ai)) (second p)) (first p))))
    (or p (grog-ai-posture ai))))

(defun grog-ai-look (ai)
  (let* ((e (grog-ai-engine ai)) (side (grog-ai-side ai)) (mem (grog-ai-memory ai)))
    (dolist (u (grog-engine-units e))
      (unless (eq (grog-unit-side u) side)
        (cond ((not (grog-alive-p u)) (remhash u mem))
              ((grog-sees-p e side u) (setf (gethash u mem) (grog-unit-square u))))))
    ;; a remembered unit that isn't where we can now see: forget it
    (let ((mine (mapcar #'grog-unit-square (grog-alive e side))) (gone nil))
      (maphash (lambda (u s) (when (and (not (grog-sees-p e side u)) (some (lambda (m) (<= (grog-distance s m) 1)) mine))
                               (push u gone)))
               mem)
      (dolist (u gone) (remhash u mem)))))

(defun grog-ai-enemies (ai)
  "(unit . square) for the enemy units it knows of."
  (let ((l nil)) (maphash (lambda (u s) (push (cons u s) l)) (grog-ai-memory ai)) l))

(defun grog-ai-begin (ai)
  "Work out what this phase needs: the threat to each square, and the goals."
  (let* ((e (grog-ai-engine ai)) (side (grog-ai-side ai)) (enemy (grog-enemy e side))
         (threat (make-hash-table)) (enemy-at (make-hash-table)) (goals nil))
    (grog-ai-look ai)
    (setf (grog-ai-done ai) nil)
    (dolist (p (grog-ai-enemies ai))
      (let ((u (car p)) (s (cdr p)))
        (push u (gethash s enemy-at))
        (if (grog-supports-p u)
            (dolist (x (grog-within s (grog-unit-range u))) (incf (gethash x threat 0) (* 0.7 (grog-attack u))))
            (dolist (x (grog-within s (+ 1 (floor (grog-unit-max-mp u) 1.6)))) (incf (gethash x threat 0) (grog-attack u))))))
    (maphash (lambda (s o)
               (let* ((mine (eq (grog-control e s) side)) (for (getf o :for))
                      (for-me (or (null for) (eq for side))) (for-them (or (null for) (eq for enemy)))
                      (v (getf o :vp 1)))
                 (cond ((and mine for-them) (push (list (list s) v :hold) goals))
                       ((and (not mine) for-them (grog-control e s)) (push (list (list s) v :retake) goals))
                       ((and (not mine) (or for-me for-them)) (push (list (list s) v :take) goals))
                       ((not mine) (push (list (list s) (* v 0.5) :take) goals)))))
             (grog-engine-objectives e))
    ;; enemy units worth hunting down (worth 4 VP or more): where they were last seen
    (dolist (p (grog-ai-enemies ai))
      (let ((vp (getf (grog-unit-spec (car p)) :vp 0)))
        (when (and (>= vp 4) (> (grog-unit-max-mp (car p)) 0)) (push (list (list (cdr p)) vp :hunt) goals))))
    (setf (grog-ai-threat ai) threat (grog-ai-enemy-at ai) enemy-at (grog-ai-goals ai) goals
          (grog-ai-assign ai) (make-hash-table) (grog-ai-fields ai) (make-hash-table :test #'equal))
    (when (eq (grog-engine-phase e) :move) (grog-ai-garrisons ai))
    (let ((reserved nil))
      (maphash (lambda (u s) (unless (eql (grog-unit-square u) s) (push s reserved))) (grog-ai-assign ai))
      (setf (grog-ai-reserved ai) reserved))
    (setf (grog-ai-supplied ai) (grog-supplied e side) (grog-ai-turns-left ai) (- (grog-turns e) (grog-engine-turn e)))))

(defun grog-ai-garrisons (ai)
  "Before moving, choose the best units in reach to hold each objective, the most valuable first."
  (let* ((e (grog-ai-engine ai))
         (holds (sort (loop for g in (grog-ai-goals ai) when (eq (third g) :hold) collect (cons (second g) (car (first g))))
                      #'> :key #'car))
         (line (remove-if (lambda (u) (or (grog-supports-p u) (<= (grog-attack-full u) 0))) (grog-alive e (grog-ai-side ai))))
         (parents (make-hash-table)))
    (dolist (u line) (setf (gethash u parents) (nth-value 1 (grog-reachable e u))))
    (dolist (hv holds)
      (let* ((value (car hv)) (s (cdr hv)) (danger (gethash s (grog-ai-threat ai) 0))
             (need (max (+ 3 (* value 1.2)) (* danger 0.45))) (have 0) (room (grog-stack-at e s)))
        (unless (and (< value 3) (= danger 0))
          (let ((cands (remove-if-not (lambda (u) (and (not (gethash u (grog-ai-assign ai)))
                                                       (or (eql (grog-unit-square u) s)
                                                           (nth-value 1 (gethash s (gethash u parents))))))
                                      line)))
            (setq cands (sort cands (lambda (a b)
                                      (let ((ka (list (- (grog-defense a)) (if (eql (grog-unit-square a) s) 0 1) (grog-distance (grog-unit-square a) s)))
                                            (kb (list (- (grog-defense b)) (if (eql (grog-unit-square b) s) 0 1) (grog-distance (grog-unit-square b) s))))
                                        (%grog-list< ka kb)))))
            (dolist (u cands)
              (when (or (>= have need) (< room (grog-stack u))) (return))
              (setf (gethash u (grog-ai-assign ai)) s)
              (incf have (grog-defense u))
              (decf room (grog-stack u)))))))))

(defun %grog-list< (a b)
  (loop for x in a for y in b do (cond ((< x y) (return t)) ((> x y) (return nil))) finally (return nil)))

(defun grog-ai-field (ai squares mclass)
  "Movement cost from every square to the nearest of SQUARES for a unit of MCLASS, ignoring other units."
  (let ((key (list squares mclass)) (e (grog-ai-engine ai)))
    (or (gethash key (grog-ai-fields ai))
        (let ((dist (make-hash-table)) (heap (make-grog-heap)))
          (dolist (s squares) (when (grog-on-map-p e s) (setf (gethash s dist) 0) (grog-heap-push heap 0 s)))
          (loop (multiple-value-bind (c s) (grog-heap-pop heap)
                  (unless c (return))
                  (when (<= c (gethash s dist))
                    (dolist (n (grog-neighbours s))
                      (when (grog-on-map-p e n)
                        (let ((k (grog-enter-cost e nil n s mclass)))
                          (when (and k (< (+ c k) (gethash n dist 100000)))
                            (setf (gethash n dist) (+ c k))
                            (grog-heap-push heap (+ c k) n))))))))
          (setf (gethash key (grog-ai-fields ai)) dist)))))

(defun grog-ai-next-action (ai)
  "What the computer does next: (:move unit square), (:attack square attackers guns) or (:end)."
  (let ((e (grog-ai-engine ai)))
    (if (or (grog-engine-over e) (not (eq (grog-side e) (grog-ai-side ai))))
        (list :end)
        (let ((key (list (grog-engine-turn e) (grog-side e) (grog-engine-phase e))))
          (unless (equal key (grog-ai-key ai))
            (setf (grog-ai-key ai) key)
            (grog-ai-begin ai))
          (if (grog-moving-p e) (grog-ai-next-move ai) (grog-ai-next-attack ai))))))

(defun grog-ai-order (ai)
  "The units still to move: any standing on a square a garrison is coming to, then line units nearest the enemy
first, then artillery and headquarters."
  (let* ((e (grog-ai-engine ai))
         (units (remove-if (lambda (u) (or (member u (grog-ai-done ai)) (<= (grog-unit-mp u) 0))) (grog-alive e (grog-ai-side ai))))
         (last-seen (mapcar #'cdr (grog-ai-enemies ai)))
         (holds (loop for g in (grog-ai-goals ai) when (eq (third g) :hold) collect (car (first g)))))
    (flet ((near (u) (reduce #'min (mapcar (lambda (s) (grog-distance (grog-unit-square u) s)) last-seen) :initial-value 99))
           (rank (u) (cond ((and (member (grog-unit-square u) holds) (> (grog-stack u) 0)
                                 (not (eql (gethash u (grog-ai-assign ai)) (grog-unit-square u))))
                            0)
                           ((or (grog-supports-p u) (<= (grog-attack-full u) 0)) 2)
                           (t 1))))
      (stable-sort units (lambda (a b) (%grog-list< (list (rank a) (near a)) (list (rank b) (near b))))))))

(defun grog-ai-next-move (ai)
  (dolist (u (grog-ai-order ai) (list :end))
    (push u (grog-ai-done ai))
    (let ((dest (grog-ai-best-square ai u)))
      (when (and dest (not (eql dest (grog-unit-square u)))) (return (list :move u dest))))))

(defun grog-ai-best-square (ai u)
  (let* ((reach (grog-reachable (grog-ai-engine ai) u)) (best nil) (best-score nil)
         (noise (* (- 2.0 (grog-ai-skill ai)) 1.5)) (cands (list (grog-unit-square u))))
    (maphash (lambda (s v) (declare (ignore v)) (push s cands)) reach)
    (dolist (s cands best)
      (let ((sc (+ (grog-ai-score ai u s) (if (> noise 0) (random noise (grog-ai-rng ai)) 0))))
        (when (or (null best-score) (> sc best-score)) (setq best s best-score sc))))))

(defun grog-ai-stack-defense (ai u s)
  (+ (grog-defense u) (reduce #'+ (mapcar #'grog-defense (remove u (grog-at (grog-ai-engine ai) s (grog-ai-side ai)))))))

(defun grog-ai-score (ai u s)
  "How good square S is for unit U to end its move in."
  (let* ((e (grog-ai-engine ai)) (attack (eq (grog-ai-posture-of ai u) :attack)) (tr (grog-terrain e s))
         (shift (getf tr :shift 0)) (sc 0.0) (assigned (gethash u (grog-ai-assign ai))))
    ;; goals
    (dolist (g (grog-ai-goals ai))
      (destructuring-bind (squares value kind) g
        (let ((d (gethash s (grog-ai-field ai squares (grog-move-class u)))))
          (when d
            (case kind
              (:take (incf sc (/ (* value (if attack 3.0 1.2)) (+ 1 (/ d 2)))))
              (:retake (incf sc (/ (* value 3.0) (+ 1 (/ d 2))))
                       (when (and (<= d 1) (> (grog-attack u) 0)) (incf sc (* value 0.8))))
              (:hunt (when (and attack (> (grog-attack u) 0))
                       (incf sc (/ (* value 1.5) (+ 1 (/ (max 0 (- d (grog-unit-range u))) 2))))))
              (:hold
               (let ((h0 (car squares)))
                 (cond ((eql assigned h0) (incf sc (if (= d 0) 60 (/ 30.0 (+ 1 d)))))
                       (assigned)
                       (t (let* ((danger (gethash h0 (grog-ai-threat ai) 0)) (need (max (+ 3 (* value 1.2)) (* danger 0.45)))
                                 (have (reduce #'+ (mapcar #'grog-defense
                                                           (remove-if (lambda (x) (or (eq x u) (grog-supports-p x)))
                                                                      (grog-at e h0 (grog-ai-side ai))))))
                                 (rear (or (grog-supports-p u) (<= (grog-attack-full u) 0)))
                                 (short (if rear 0 (/ (max 0.0 (- need have)) need))))
                            (unless (and rear (= d 0))
                              (if (= d 0)
                                  (incf sc (* value (if attack 1.5 3) (min 1.0 (+ short 0.2))))
                                  (incf sc (/ (* value (if attack 0.3 1.0) (+ 0.3 short)) (+ 1 d)))))))))))))))
    ;; make way for a garrison on its way
    (when (and (member s (grog-ai-reserved ai)) (not (eql assigned s))) (decf sc 30))
    ;; terrain and supply
    (decf sc (* shift (if attack 1.2 2.5)))
    (unless (or (eq (grog-ai-supplied ai) :all) (gethash s (grog-ai-supplied ai))) (decf sc 6))
    ;; danger: enemy strength that could hit this square, against the stack
    (let ((threat (gethash s (grog-ai-threat ai) 0)))
      (when (> threat 0)
        (let* ((dfn (* (grog-ai-stack-defense ai u s) (+ 1 (* 0.5 (- shift))))) (ratio (/ (* threat 0.5) (max 1 dfn))))
          (when (> ratio 1.5)
            (decf sc (* (- ratio 1.5) (if attack 2 4) (grog-unit-steps u)
                        (/ (getf (grog-unit-spec u) :vp (grog-unit-steps u)) (grog-unit-steps u)))))))
      ;; contact
      (let ((adj (loop for n in (grog-neighbours s) append (gethash n (grog-ai-enemy-at ai)))))
        (cond ((grog-supports-p u)
               (incf sc (* 1.5 (min 4 (count-if (lambda (p) (<= (grog-distance s (cdr p)) (grog-unit-range u))) (grog-ai-enemies ai)))))
               (dolist (g (grog-ai-goals ai))
                 (when (and (eq (third g) :hold) (<= (grog-distance s (car (first g))) (grog-unit-range u)))
                   (incf sc (* (min (second g) 12) (if attack 0.2 0.6)))))
               (when adj (decf sc 12))
               (decf sc (* threat 0.05)))
              ((eq (grog-unit-kind u) :hq)
               (decf sc (* threat 0.3))
               (when adj (decf sc 15)))
              (adj
               (let ((weak (reduce #'min (loop for n in (grog-neighbours s)
                                               when (gethash n (grog-ai-enemy-at ai))
                                                 collect (reduce #'+ (mapcar #'grog-defense (gethash n (grog-ai-enemy-at ai))))))))
                 (incf sc (if attack (+ 3 (* 0.6 (max 0 (- (grog-attack u) weak)))) 0.5)))))))
    ;; stay where you are, all else equal
    (when (eql s (grog-unit-square u)) (incf sc 0.3))
    (let ((hook (grog-hook e :ai-score))) (when hook (setq sc (funcall hook ai u s sc))))
    sc))

(defun grog-ai-expected (ai target attackers guns)
  "What an attack is worth on average: (values worth odds)."
  (let* ((e (grog-ai-engine ai)) (side (grog-ai-side ai)) (o (grog-odds e target attackers guns)))
    (if (< (getf o :final) 0)
        (values -99 o)
        (let* ((defenders (remove side (grog-at e target) :key #'grog-unit-side))
               (dsteps (reduce #'+ (mapcar #'grog-unit-steps defenders)))
               (asteps (reduce #'+ (mapcar #'grog-unit-steps attackers)))
               (obj (grog-objective e target)) (objv 0))
          (when obj
            (setq objv (getf obj :vp 1))
            (let ((enemy-scores (not (eq (getf obj :for (grog-enemy e side)) side))))
              (cond ((and enemy-scores (eq (grog-control e target) side)) (setq objv (* objv 0.4)))
                    ((and enemy-scores (grog-control e target))
                     (setq objv (* objv 2 (if (< (- (grog-turns e) (grog-engine-turn e)) 3) 1.5 1)))))))
          (let* ((worth (reduce #'+ (mapcar (lambda (x) (getf (grog-unit-spec x) :vp (grog-unit-steps x))) defenders)))
                 (dval (+ (/ worth (max 1 dsteps)) (* 0.1 (/ (reduce #'+ (mapcar #'grog-attack defenders)) (max 1 dsteps)))))
                 (all (append attackers guns))
                 (bold (>= (* 2 (count-if (lambda (x) (eq (grog-ai-posture-of ai x) :attack)) all)) (length all)))
                 (aval (if bold 1.0 1.4)) (total 0.0) (outcomes (grog-outcomes e (getf o :final))))
            (dolist (res outcomes)
              (let* ((dl (if (getf res :de) dsteps (min (getf res :d) dsteps)))
                     (al (cond ((getf o :bombard) 0) ((getf res :ae) asteps) (t (min (getf res :a) asteps))))
                     (v (- (* dl dval) (* al aval))))
                (cond ((and (> (getf res :retreat) 0) (< dl dsteps)) (incf v (+ 0.6 (if attackers (* objv 0.8) 0))))
                      ((and (>= dl dsteps) attackers) (incf v objv)))
                (incf total v)))
            (values (/ total (length outcomes)) o))))))

(defun grog-ai-next-attack (ai)
  (let* ((e (grog-ai-engine ai)) (caution (* (- 1.0 (grog-ai-skill ai)) 0.3)) (best nil) (best-score nil))
    (dolist (target (grog-targets e))
      (let ((att (sort (copy-list (grog-attackers-for e target)) #'> :key #'grog-attack))
            (sup (sort (copy-list (grog-supporters-for e target)) #'> :key #'grog-attack)))
        (loop for k from 0 to (length att)
              do (loop for j from 0 to (length sup)
                       do (unless (and (= k 0) (= j 0))
                            (let ((a (subseq att 0 k)) (s (subseq sup 0 j)))
                              (multiple-value-bind (v o) (grog-ai-expected ai target a s)
                                (when (>= (getf o :final) 0)
                                  (let* ((all (append a s))
                                         (bold (>= (* 2 (count-if (lambda (x) (eq (grog-ai-posture-of ai x) :attack)) all)) (length all)))
                                         (score (- v (+ (* 0.12 k) (* 0.08 j) (if (= k 0) 0.1 0))
                                                   (if (> (grog-ai-skill ai) 2) 0 (random (+ 0.001 (* (- 2 (grog-ai-skill ai)) 0.15)) (grog-ai-rng ai)))
                                                   (if bold 0.15 0.35) caution)))
                                    (when (or (null best-score) (> score best-score))
                                      (setq best (list :attack target a s) best-score score)))))))))))
    (if (and best (> best-score 0)) best (list :end))))

(defun grog-ai-choose-advance (ai fight)
  "Which of the units that may advance into a won square should."
  (let* ((e (grog-ai-engine ai)) (side (grog-ai-side ai))
         (holds (let ((l nil))
                  (maphash (lambda (s o) (when (and (eq (grog-control e s) side) (not (eq (getf o :for (grog-enemy e side)) side)))
                                           (push s l)))
                           (grog-engine-objectives e))
                  l))
         (cands (remove-if (lambda (u) (or (not (grog-alive-p u)) (member (grog-unit-square u) holds))) (grog-fight-advance fight)))
         (target (grog-fight-target fight)))
    (when cands
      (let ((want (cond ((or (grog-objective e target) (< (getf (grog-terrain e target) :shift 0) 0)) (grog-stack-at e target))
                        ((notany (lambda (u) (eq (grog-ai-posture-of ai u) :attack)) cands) 0)
                        (t 1))))
        (setq cands (sort (copy-list cands) #'> :key #'grog-defense))
        (subseq cands 0 (min want (length cands)))))))

(defun grog-ai-act (ai)
  "Do the computer's next action.  Returns it: (:move unit square), (:attack square attackers guns fight) or
(:end), after ending the phase."
  (let* ((e (grog-ai-engine ai)) (a (grog-ai-next-action ai)))
    (case (car a)
      (:move (grog-move e (second a) (third a)) a)
      (:attack (let ((f (grog-resolve e (second a) (third a) (fourth a))))
                 (when (grog-fight-vacated f) (grog-advance e (grog-ai-choose-advance ai f) (second a)))
                 (append a (list f))))
      (t (grog-end-phase e) a))))

(defun grog-play-out (e ais &optional (limit 5000))
  "Play E to the end with the computer players AIS (one per side).  Returns the winner."
  (loop repeat limit
        until (grog-engine-over e)
        do (grog-ai-act (find (grog-side e) ais :key #'grog-ai-side)))
  (grog-engine-winner e))
