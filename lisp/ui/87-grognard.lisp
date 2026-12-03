;;;; 87-grognard.lisp -- Grognard: square-and-counter wargames.  The board, the rules and the computer player.
;;;;
;;;; A Lisp sibling of the Grognard hex-and-counter engine, played on squares instead of hexes.  A battle is a
;;;; scenario (DEFINE-GROGNARD-SCENARIO): a map drawn as rows of characters, the sides, the counters, the objectives
;;;; and any rules of its own, given as hook functions.  The engine knows nothing about screens, so the window
;;;; (87-grognard-window.lisp), the computer player and the tests all play through the same calls:
;;;;
;;;;   (gg-reachable e unit)               where a unit can move this phase: square -> (cost . parent)
;;;;   (gg-move e unit square)             move it there
;;;;   (gg-attackers-for e square), (gg-supporters-for e square)
;;;;   (gg-odds e square attackers guns)  the odds and column shifts
;;;;   (gg-resolve e square attackers guns)  fight it out
;;;;   (gg-advance e units square)         take ground after a fight
;;;;   (gg-end-phase e)                    movement -> combat -> the other side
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

;;; ---- squares --------------------------------------------------------------------------------------------------

(defun gg-sq (col row) (+ (* col 100) row))
(defun gg-col (s) (floor s 100))
(defun gg-row (s) (mod s 100))

(defun gg-parse (x)
  "A square from \"0705\" (column 7, row 5) or an integer."
  (if (integerp x) x (parse-integer x)))

(defun gg-square-name (s) (format nil "~2,'0D~2,'0D" (gg-col s) (gg-row s)))

(defparameter *gg-directions* '((0 . -1) (1 . 0) (0 . 1) (-1 . 0) (1 . -1) (1 . 1) (-1 . 1) (-1 . -1)))

(defun gg-neighbours (s)
  "The eight squares around S (some may be off the map)."
  (let ((c (gg-col s)) (r (gg-row s)))
    (mapcar (lambda (d) (gg-sq (+ c (car d)) (+ r (cdr d)))) *gg-directions*)))

(defun gg-distance (a b)
  "Steps from A to B, a diagonal step counting one."
  (max (abs (- (gg-col a) (gg-col b))) (abs (- (gg-row a) (gg-row b)))))

(defun gg-diagonal-p (a b) (and (/= (gg-col a) (gg-col b)) (/= (gg-row a) (gg-row b))))

(defun gg-within (s n)
  "The squares within N steps of S, S included."
  (let ((c (gg-col s)) (r (gg-row s)) (l nil))
    (loop for dc from (- n) to n
          do (loop for dr from (- n) to n
                   do (when (and (> (+ c dc) 0) (> (+ r dr) 0)) (push (gg-sq (+ c dc) (+ r dr)) l))))
    l))

(defun gg-line (a b)
  "The squares of a straight line from A to B, each a neighbour of the one before."
  (let* ((n (gg-distance a b)) (c0 (gg-col a)) (r0 (gg-row a)) (dc (- (gg-col b) c0)) (dr (- (gg-row b) r0)))
    (if (= n 0)
        (list a)
        (loop for i from 0 to n collect (gg-sq (+ c0 (round (* i dc) n)) (+ r0 (round (* i dr) n)))))))

;;; a binary heap of (cost . item), for the searches

(defstruct (gg-heap (:constructor make-gg-heap ())) (v (make-array 64)) (n 0))

(defun gg-heap-push (h cost item)
  (when (= (gg-heap-n h) (length (gg-heap-v h)))
    (let ((nv (make-array (* 2 (length (gg-heap-v h))))))
      (replace nv (gg-heap-v h))
      (setf (gg-heap-v h) nv)))
  (let ((v (gg-heap-v h)) (i (gg-heap-n h)))
    (setf (gg-heap-n h) (+ i 1))
    (loop while (> i 0)
          do (let ((p (floor (- i 1) 2)))
               (if (< cost (car (svref v p)))
                   (setf (svref v i) (svref v p) i p)
                   (return))))
    (setf (svref v i) (cons cost item))))

(defun gg-heap-pop (h)
  "The cheapest entry: (values cost item), or NIL when the heap is empty."
  (let ((v (gg-heap-v h)) (n (gg-heap-n h)))
    (when (> n 0)
      (let ((top (svref v 0)) (last (svref v (- n 1))) (i 0) (n (- n 1)))
        (setf (gg-heap-n h) n)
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

(defvar *gg-colours* (make-hash-table :test #'equal))

(defun gg-colour (x)
  "An RGB colour from \"#rrggbb\" (or a colour already)."
  (cond ((integerp x) x)
        ((null x) (rgb 128 128 128))
        (t (or (gethash x *gg-colours*)
               (setf (gethash x *gg-colours*)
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

(defparameter *gg-terrain*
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

(defparameter *gg-legend*
  '((#\. . :clear) (#\, . :clear) (#\: . :fields) (#\f . :woods) (#\F . :forest) (#\h . :hills) (#\r . :rough)
    (#\m . :marsh) (#\t . :town) (#\C . :city) (#\~ . :water) (#\Space . nil))
  "Map characters -> terrain (NIL: off the map).  A scenario adds its own with :LEGEND.")

(defparameter *gg-road-types*
  '((:road :name "Road" :colour "#d8c8a0" :edge "#4a3a28" :width 2 :cost (:foot 0.5 :track 0.5 :wheel 0.5))
    (:trail :name "Trail" :colour "#c8b088" :edge "#6a5438" :width 1 :cost (:foot 1 :track 1 :wheel 1))))

;;; Unit types: :symbol (the NATO symbol on the counter), :picture (what it shows in the :pictures style, if not the
;;; picture of its symbol: :infantry :horse :artillery :armor :mech :recon :antitank :engineer :hq), :move (movement class), :zoc (NIL: no zone of control),
;;; :support (fires into fights within its range instead of attacking), :armor (gains a column attacking into open
;;; ground), :at (cancels that), :spot (how far it sees), :stack (how much of the stacking limit it takes), :fate
;;; (what the log says when it is lost).  A scenario adds or changes types with :UNIT-TYPES.
(defparameter *gg-unit-types*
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

(defun gg-merge-plist (base over)
  "OVER's properties, then BASE's that OVER doesn't have."
  (let ((out (copy-list over)))
    (loop for (k v) on base by #'cddr
          do (unless (getf-p over k) (setq out (append out (list k v)))))
    out))

(defun getf-p (plist key)
  (loop for k in plist by #'cddr thereis (eq k key)))

(defun gg-merge-table (stock changes default)
  "STOCK (an alist of id -> plist) with each entry of CHANGES merged over the stock one of that id (or DEFAULT's)."
  (let ((out (copy-list stock)))
    (dolist (c changes out)
      (let ((base (cdr (or (assoc (car c) out) (assoc default stock)))))
        (setq out (cons (cons (car c) (gg-merge-plist base (cdr c))) (remove (car c) out :key #'car)))))))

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

;;; A scenario's :SIDES is a list of plists, one a side:
;;;   :id        a keyword (:br)                  :name, :adj  "British", "British"
;;;   :colour    the background of its counters   :ink  the colour of the symbols and numbers on them
;;;   :posture   :attack or :defend, for the computer player
;;;   :about     what the side is trying to do
;;; Every counter of a side has its colours, so the two sides are told apart at a glance.

(defstruct gg-scenario
  id title subtitle intro sides order (turns 10) (stack 2) fog (defensive-fire 2) (step-vp 0)
  legend terrain map roads labels objectives supply unit-types units help hooks (crt nil) (style :nato))

(defvar *gg-scenarios* nil "Scenarios, in the order they were defined.")

(defun gg-register-scenario (s)
  (setq *gg-scenarios* (append (remove (gg-scenario-id s) *gg-scenarios* :key #'gg-scenario-id) (list s)))
  (gg-scenario-id s))

(defmacro define-grognard-scenario (name &rest options)
  "Define a scenario named NAME (a symbol) from the keyword OPTIONS of MAKE-GG-SCENARIO."
  `(gg-register-scenario (make-gg-scenario :id ',name ,@options)))

(defun gg-find-scenario (id)
  (or (find id *gg-scenarios* :key #'gg-scenario-id)
      (find-if (lambda (s) (string-equal (string id) (symbol-name (gg-scenario-id s)))) *gg-scenarios*)))

;;; ---- the combat results table ---------------------------------------------------------------------------------
;;; Columns are odds (attack:defence, rounded down in the defender's favour), rows the roll of one die.
;;;   A1, A2  the attackers lose 1 or 2 steps   D1, D2  the defenders do   DR  the defenders retreat a square
;;;   D1R     both   EX  each side loses a step   DE, AE  eliminated   -  nothing happens

(defparameter *gg-crt*
  '(("1:2" "1:1" "1.5:1" "2:1" "3:1" "4:1" "5:1" "6:1")
    ("A2" "A1" "A1" "A1" "EX" "DR" "D1R" "D1R")
    ("A1" "A1" "A1" "EX" "DR" "D1R" "D1R" "D2R")
    ("A1" "A1" "-" "DR" "D1R" "D1R" "D2R" "D2R")
    ("A1" "-" "EX" "D1R" "D1R" "D2R" "D2R" "DE")
    ("-" "EX" "DR" "D1R" "D2R" "D2R" "DE" "DE")
    ("-" "DR" "D1R" "D2R" "D2R" "DE" "DE" "DE")))

(defun gg-ratio (column)
  "\"3:2\" or \"1.5:1\" -> 1.5."
  (let* ((p (position #\: column)) (a (read-from-string (subseq column 0 p))) (b (read-from-string (subseq column (+ p 1)))))
    (/ a b)))

(defun gg-parse-result (s)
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

(defstruct gg-unit
  id name long side kind type spec size formation max-steps steps range max-mp
  square status arrive entry (mp 0) moved attacked fired dfired oos seen started)

(defun gg-get (u key &optional default)
  "KEY from the unit's own spec, else from its type, else DEFAULT."
  (let ((spec (gg-unit-spec u)))
    (if (getf-p spec key)
        (getf spec key)
        (let ((ty (gg-unit-type u)))
          (if (getf-p ty key) (getf ty key) default)))))

(defun gg-alive-p (u) (eq (gg-unit-status u) :map))
(defun gg-move-class (u) (gg-get u :move :foot))
(defun gg-attack-full (u) (getf (gg-unit-spec u) :a 0))

(defun %gg-value (u full reduced)
  (let ((steps (gg-unit-steps u)) (max (gg-unit-max-steps u)))
    (cond ((>= steps max) full)
          ((and (<= steps 1) reduced) reduced)
          ((<= full 0) 0)
          (t (max 1 (ceiling (* full steps) max))))))

(defun gg-attack (u) (%gg-value u (gg-attack-full u) (getf (gg-unit-spec u) :ra)))
(defun gg-defense (u) (%gg-value u (getf (gg-unit-spec u) :d 1) (getf (gg-unit-spec u) :rd)))
(defun gg-supports-p (u) (and (gg-get u :support) (> (gg-unit-range u) 0)))
(defun gg-zoc-p (u) (let ((z (getf (gg-unit-spec u) :zoc :none)))
                      (if (eq z :none) (and (gg-get u :zoc t) (> (gg-attack-full u) 0)) z)))
(defun gg-armor-p (u) (gg-get u :armor))
(defun gg-at-p (u) (gg-get u :at))
(defun gg-stack (u) (gg-get u :stack 1))
(defun gg-spot (u) (gg-get u :spot 2))

(defun gg-values (u)
  "What the counter's bottom line says: attack-defence-movement, with the range for units that fire from afar."
  (if (or (gg-supports-p u) (> (gg-unit-range u) 1))
      (format nil "~D(~D)-~D-~D" (gg-attack u) (gg-unit-range u) (gg-defense u) (gg-unit-max-mp u))
      (format nil "~D-~D-~D" (gg-attack u) (gg-defense u) (gg-unit-max-mp u))))

(defun gg-unit-type-name (u) (gg-get u :name ""))

;;; ---- the engine -----------------------------------------------------------------------------------------------

(defstruct gg-engine
  scenario cols rows terrain tdefs roads road-types objectives labels units unit-table types legend
  (turn 1) (active 0) (phase :move) control lost bonus log over winner result hit flags cache rng events)

(defun gg-hook (e key) (getf (gg-scenario-hooks (gg-engine-scenario e)) key))

(defun gg-squares (e spec)
  "Squares from a spec: :N :S :E :W (an edge), \"0705\", or a list of either."
  (cond ((null spec) nil)
        ((consp spec) (mapcan (lambda (x) (gg-squares e x)) spec))
        ((member spec '(:n :s :e :w))
         (let ((out nil))
           (maphash (lambda (s tr) (declare (ignore tr))
                      (when (case spec (:n (= (gg-row s) 1)) (:s (= (gg-row s) (gg-engine-rows e)))
                                       (:w (= (gg-col s) 1)) (:e (= (gg-col s) (gg-engine-cols e))))
                        (push s out)))
                    (gg-engine-terrain e))
           (sort out #'<)))
        (t (list (gg-parse spec)))))

(defun %gg-road-key (a b) (if (< a b) (+ (* a 10000) b) (+ (* b 10000) a)))

(defun gg-new-engine (scenario &key (random-state (make-random-state t)))
  "A new game of SCENARIO (a GG-SCENARIO or its id), ready for the first side's first move."
  (let* ((sc (if (gg-scenario-p scenario) scenario (gg-find-scenario scenario)))
         (e (make-gg-engine :scenario sc :rng random-state :terrain (make-hash-table) :roads (make-hash-table)
                            :objectives (make-hash-table) :control (make-hash-table) :lost (make-hash-table)
                            :bonus (make-hash-table) :flags (make-hash-table :test #'equal)
                            :cache (make-hash-table :test #'equal) :unit-table (make-hash-table))))
    (unless sc (error "No Grognard scenario ~S" scenario))
    (setf (gg-engine-tdefs e) (gg-merge-table *gg-terrain* (gg-scenario-terrain sc) :clear)
          (gg-engine-road-types e) *gg-road-types*
          (gg-engine-types e) (gg-merge-table *gg-unit-types* (gg-scenario-unit-types sc) :infantry)
          (gg-engine-legend e) (append (gg-scenario-legend sc) *gg-legend*))
    ;; the map
    (let ((rows (gg-scenario-map sc)))
      (setf (gg-engine-rows e) (length rows) (gg-engine-cols e) (reduce #'max (mapcar #'length rows)))
      (loop for row in rows for r from 1
            do (loop for ch across row for c from 1
                     do (let ((l (assoc ch (gg-engine-legend e))))
                          (unless l (error "Map square ~A: no legend for ~S" (gg-square-name (gg-sq c r)) ch))
                          (when (cdr l)
                            (unless (assoc (cdr l) (gg-engine-tdefs e)) (error "Map: no terrain ~S" (cdr l)))
                            (setf (gethash (gg-sq c r) (gg-engine-terrain e)) (cdr l)))))))
    ;; roads: waypoints, the road running straight from each to the next
    (dolist (rd (gg-scenario-roads sc))
      (let* ((pts (mapcar #'gg-parse (cdr rd))) (path (list (car pts))))
        (dolist (p (cdr pts)) (setq path (append path (cdr (gg-line (car (last path)) p)))))
        (loop for (a b) on path while b do (setf (gethash (%gg-road-key a b) (gg-engine-roads e)) (car rd)))))
    (setf (gg-engine-labels e) (mapcar (lambda (l) (cons (gg-parse (car l)) (cdr l))) (gg-scenario-labels sc)))
    (dolist (o (gg-scenario-objectives sc))
      (let ((s (gg-parse (car o))) (spec (cdr o)))
        (setf (gethash s (gg-engine-objectives e))
              (gg-merge-plist (list :vp 1 :name (or (cdr (assoc s (gg-engine-labels e))) (gg-square-name s))) spec))
        (when (getf spec :owner) (setf (gethash s (gg-engine-control e)) (getf spec :owner)))))
    ;; the units
    (dolist (spec (gg-scenario-units sc))
      (let* ((kind (getf spec :type :infantry))
             (u (make-gg-unit :id (getf spec :id) :name (getf spec :name (string-upcase (string (getf spec :id))))
                              :side (getf spec :side) :kind kind
                              :type (cdr (or (assoc kind (gg-engine-types e)) (assoc :infantry (gg-engine-types e))))
                              :spec spec :size (getf spec :size "") :formation (getf spec :formation "")
                              :max-steps (getf spec :steps 2) :steps (getf spec :steps 2)
                              :range (getf spec :range 0) :max-mp (getf spec :m 4))))
        (setf (gg-unit-long u) (getf spec :long (gg-unit-name u)))
        (if (getf spec :sq)
            (setf (gg-unit-square u) (gg-parse (getf spec :sq)) (gg-unit-status u) :map (gg-unit-arrive u) 0)
            (setf (gg-unit-status u) :pending (gg-unit-arrive u) (getf spec :arrive 1)
                  (gg-unit-entry u) (let ((at (getf spec :at))) (mapcar #'gg-parse (if (listp at) at (list at))))))
        (setf (gg-unit-mp u) (gg-unit-max-mp u) (gethash (gg-unit-id u) (gg-engine-unit-table e)) u)
        (push u (gg-engine-units e))))
    (setf (gg-engine-units e) (nreverse (gg-engine-units e)))
    (dolist (s (gg-side-ids e)) (setf (gethash s (gg-engine-lost e)) 0 (gethash s (gg-engine-bonus e)) 0))
    (gg-begin-player-turn e)
    e))

(defun gg-side-ids (e) (mapcar (lambda (s) (getf s :id)) (gg-scenario-sides (gg-engine-scenario e))))
(defun gg-order (e) (or (gg-scenario-order (gg-engine-scenario e)) (gg-side-ids e)))
(defun gg-side (e) "The side playing now." (nth (gg-engine-active e) (gg-order e)))
(defun gg-side-spec (e side) (find side (gg-scenario-sides (gg-engine-scenario e)) :key (lambda (s) (getf s :id))))
(defun gg-side-name (e side &optional (key :name)) (getf (gg-side-spec e side) key (string side)))
(defun gg-enemies (e side) (remove side (gg-side-ids e)))
(defun gg-enemy (e side) (car (gg-enemies e side)))
(defun gg-turns (e) (gg-scenario-turns (gg-engine-scenario e)))
(defun gg-unit (e id) (gethash id (gg-engine-unit-table e)))

(defun gg-changed (e) (clrhash (gg-engine-cache e)))

(defun gg-cached (e key fn)
  (multiple-value-bind (v found) (gethash key (gg-engine-cache e))
    (if found v (setf (gethash key (gg-engine-cache e)) (funcall fn)))))

(defun gg-say (e fmt &rest args)
  "Add a line to the game's log."
  (let ((text (apply #'format nil fmt args)))
    (push text (gg-engine-log e))
    (when (> (length (gg-engine-log e)) 300) (setf (gg-engine-log e) (subseq (gg-engine-log e) 0 200)))
    text))

(defun gg-event (e &rest event) (push event (gg-engine-events e)))

(defun gg-flag (e key &optional default) (gethash key (gg-engine-flags e) default))
(defun (setf gg-flag) (value e key) (setf (gethash key (gg-engine-flags e)) value))

(defun gg-alive (e &optional side)
  (remove-if-not (lambda (u) (and (gg-alive-p u) (or (null side) (eq (gg-unit-side u) side)))) (gg-engine-units e)))

(defun gg-at (e square &optional side)
  (remove-if-not (lambda (u) (and (gg-alive-p u) (eql (gg-unit-square u) square) (or (null side) (eq (gg-unit-side u) side))))
                 (gg-engine-units e)))

(defun gg-terrain-id (e square) (gethash square (gg-engine-terrain e)))
(defun gg-terrain (e square) (let ((id (gg-terrain-id e square))) (and id (cdr (assoc id (gg-engine-tdefs e))))))
(defun gg-on-map-p (e square) (and (gg-terrain-id e square) t))
(defun gg-road (e a b) (gethash (%gg-road-key a b) (gg-engine-roads e)))
(defun gg-has-road-p (e square) (some (lambda (n) (gg-road e square n)) (gg-neighbours square)))
(defun gg-objective (e square) (gethash square (gg-engine-objectives e)))
(defun gg-control (e square) (gethash square (gg-engine-control e)))

(defun gg-place (e square)
  "A square's name: the objective or label there, or its number."
  (let ((o (gg-objective e square)))
    (cond (o (getf o :name))
          ((assoc square (gg-engine-labels e)) (cdr (assoc square (gg-engine-labels e))))
          (t (gg-square-name square)))))

(defun gg-date (e &optional (turn (gg-engine-turn e)))
  "(values date time) for TURN."
  (let ((fn (getf (gg-scenario-hooks (gg-engine-scenario e)) :turn-name)))
    (if fn (funcall fn turn) (values (format nil "Turn ~D" turn) ""))))

(defun gg-held-p (e u)
  "Waiting for the order to go (its :release turn has not come)."
  (let ((r (getf (gg-unit-spec u) :release))) (and r (< (gg-engine-turn e) r))))

(defun gg-moving-p (e) (eq (gg-engine-phase e) :move))

;;; ---- zones of control and stacking -----------------------------------------------------------------------------

(defun gg-zoc (e side)
  "Squares in the zone of control of SIDE's units (a hash table)."
  (gg-cached e (list :zoc side)
             (lambda ()
               (let ((z (make-hash-table)))
                 (dolist (u (gg-alive e side) z)
                   (when (gg-zoc-p u)
                     (dolist (n (gg-neighbours (gg-unit-square u)))
                       (let ((tr (gg-terrain e n)))
                         (when (and tr (not (getf tr :impassable))) (setf (gethash n z) t))))))))))

(defun gg-enemy-zoc (e side)
  (gg-cached e (list :ezoc side)
             (lambda ()
               (let ((z (make-hash-table)))
                 (dolist (en (gg-enemies e side) z)
                   (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k z) t)) (gg-zoc e en)))))))

(defun gg-enemy-squares (e side)
  (gg-cached e (list :esq side)
             (lambda ()
               (let ((h (make-hash-table)))
                 (dolist (u (gg-engine-units e) h)
                   (when (and (gg-alive-p u) (not (eq (gg-unit-side u) side))) (setf (gethash (gg-unit-square u) h) t)))))))

(defun gg-stack-at (e square)
  (let ((tr (gg-terrain e square))) (getf tr :stack (gg-scenario-stack (gg-engine-scenario e)))))

(defun gg-room-p (e square u)
  "Whether U can stop in SQ without breaking the stacking limit."
  (let ((n 0))
    (dolist (x (gg-at e square (gg-unit-side u))) (unless (eq x u) (incf n (gg-stack x))))
    (<= (+ n (gg-stack u)) (gg-stack-at e square))))

;;; ---- movement -------------------------------------------------------------------------------------------------

(defun gg-enter-cost (e u a b &optional (mclass (and u (gg-move-class u))))
  "Movement points for unit U (of MCLASS) to go from A into its neighbour B, or NIL if it can't."
  (let ((tr (gg-terrain e b)))
    (when (and tr (not (getf tr :impassable)))
      (let* ((road (gg-road e a b))
             (c (and road (getf (getf (cdr (assoc road (gg-engine-road-types e))) :cost) mclass))))
        (unless c
          (let ((m (getf tr :move)))
            (setq c (if (getf-p m mclass) (getf m mclass) (getf m :foot)))
            (when (and c (gg-diagonal-p a b)) (setq c (* c 1.5)))))
        (let ((hook (gg-hook e :enter-cost)))
          (when (and c hook) (setq c (funcall hook e u a b c))))
        c))))

(defun gg-reachable (e u &optional (mp (gg-unit-mp u)))
  "Where U could end its move this phase: (values REACH PARENTS), REACH a hash table square -> (cost . parent)
for the squares it may stop in, PARENTS square -> the square it came from for every square it can get to."
  (let ((reach (make-hash-table)) (parent (make-hash-table)) (dist (make-hash-table)))
    (when (and (> mp 0) (gg-alive-p u))
      (let* ((start (gg-unit-square u)) (side (gg-unit-side u))
             (ez (gg-enemy-zoc e side)) (es (gg-enemy-squares e side))
             (friends (make-hash-table)) (fresh (and (not (gg-unit-moved u)) (>= mp (gg-unit-max-mp u))))
             (heap (make-gg-heap)))
        (dolist (x (gg-alive e side)) (unless (eq x u) (setf (gethash (gg-unit-square x) friends) t)))
        (flet ((in-ez (s) (and (gethash s ez) (not (gethash s friends)))))
          (setf (gethash start dist) 0 (gethash start parent) nil)
          (gg-heap-push heap 0 start)
          (loop (multiple-value-bind (cost s) (gg-heap-pop heap)
                  (unless cost (return))
                  (when (and (<= cost (gethash s dist)) (or (= s start) (not (in-ez s))))
                    (dolist (n (gg-neighbours s))
                      (when (and (gg-on-map-p e n) (not (gethash n es)) (not (and (in-ez s) (in-ez n))))
                        (let ((c (gg-enter-cost e u s n)))
                          (when c
                            (let ((nc (+ cost c)))
                              (when (and (> nc (+ mp 1/1000)) (= s start) fresh) (setq nc mp)) ; one square, always
                              (when (and (<= nc (+ mp 1/1000)) (< nc (gethash n dist 100000)))
                                (setf (gethash n dist) nc (gethash n parent) s)
                                (gg-heap-push heap nc n))))))))))
          (maphash (lambda (s c) (unless (or (= s start) (not (gg-room-p e s u)))
                                   (setf (gethash s reach) (cons c (gethash s parent)))))
                   dist))))
    (values reach parent)))

(defun gg-path (parents dest)
  "The squares from the start to DEST, following PARENTS."
  (let ((p (list dest)))
    (loop while (gethash (car p) parents) do (push (gethash (car p) parents) p))
    p))

(defun gg-take (e square side)
  (let ((o (gg-objective e square)))
    (when (and o (not (eq (gg-control e square) side)))
      (setf (gethash square (gg-engine-control e)) side)
      (gg-say e "The ~A take ~A." (gg-side-name e side) (getf o :name))
      (gg-event e :capture square side))))

(defun gg-move (e u dest)
  "Move U to DEST.  Returns its path, or NIL if it can't go there."
  (multiple-value-bind (reach parents) (gg-reachable e u)
    (let ((r (gethash dest reach)))
      (when r
        (let ((path (gg-path parents dest)))
          (unless (gg-unit-started u) (setf (gg-unit-started u) (gg-unit-square u)))
          (setf (gg-unit-square u) dest (gg-unit-mp u) (max 0 (- (gg-unit-mp u) (car r))) (gg-unit-moved u) t)
          (gg-changed e)
          (when (and (gethash dest (gg-enemy-zoc e (gg-unit-side u))) (= 1 (length (gg-at e dest (gg-unit-side u)))))
            (setf (gg-unit-mp u) 0))
          (dolist (s (cdr path)) (gg-take e s (gg-unit-side u)))
          (gg-event e :move (gg-unit-id u) path)
          (let ((hook (gg-hook e :on-move))) (when hook (funcall hook e u path)))
          path)))))

;;; ---- supply ---------------------------------------------------------------------------------------------------

(defun gg-supplied (e side)
  "The squares SIDE can trace supply to (a hash table), or :ALL in a scenario without supply."
  (gg-cached e (list :supply side)
             (lambda ()
               (let* ((cfg (getf (gg-scenario-supply (gg-engine-scenario e)) side))
                      (sources (remove-if-not (lambda (s) (gg-on-map-p e s)) (gg-squares e (getf cfg :from))))
                      (range (getf cfg :range 8)))
                 (if (null sources)
                     :all
                     (let ((ez (gg-enemy-zoc e side)) (es (gg-enemy-squares e side)) (friends (make-hash-table))
                           (dist (make-hash-table)) (heap (make-gg-heap)))
                       (dolist (u (gg-alive e side)) (setf (gethash (gg-unit-square u) friends) t))
                       (flet ((ok (s) (and (not (gethash s es)) (or (not (gethash s ez)) (gethash s friends)))))
                         (dolist (s sources) (when (ok s) (setf (gethash s dist) 0) (gg-heap-push heap 0 s)))
                         (loop (multiple-value-bind (cost s) (gg-heap-pop heap)
                                 (unless cost (return))
                                 (when (<= cost (gethash s dist))
                                   (dolist (n (gg-neighbours s))
                                     (let ((tr (gg-terrain e n)))
                                       (when (and tr (not (getf tr :impassable)) (ok n))
                                         (let ((nc (+ cost (if (gg-road e s n) 1/2 1))))
                                           (when (and (<= nc range) (< nc (gethash n dist 100000)))
                                             (setf (gethash n dist) nc)
                                             (gg-heap-push heap nc n))))))))))
                       dist))))))

(defun gg-supplied-p (e side square) (let ((s (gg-supplied e side))) (or (eq s :all) (and (gethash square s) t))))

;;; ---- the sequence of play -------------------------------------------------------------------------------------

(defun gg-begin-player-turn (e)
  (let ((side (gg-side e)))
    (setf (gg-engine-phase e) :move (gg-engine-hit e) nil)
    (gg-arrivals e side)
    (let ((hook (gg-hook e :on-turn))) (when hook (funcall hook e side)))
    (dolist (u (gg-alive e side))
      (setf (gg-unit-oos u) (and (not (gg-supplied-p e side (gg-unit-square u))) (gg-get u :supply t))
            (gg-unit-mp u) (if (gg-unit-oos u) (/ (gg-unit-max-mp u) 2) (gg-unit-max-mp u))
            (gg-unit-moved u) nil (gg-unit-attacked u) nil (gg-unit-fired u) nil (gg-unit-started u) nil)
      (when (gg-held-p e u) (setf (gg-unit-mp u) 0 (gg-unit-attacked u) t (gg-unit-fired u) t)))
    (dolist (u (gg-alive e))
      (setf (gg-unit-dfired u) nil)
      (unless (eq (gg-unit-side u) side) (setf (gg-unit-seen u) nil)))
    (gg-changed e)
    (gg-say e "Turn ~D: ~A." (gg-engine-turn e) (gg-side-name e side))
    (let ((oos (count-if #'gg-unit-oos (gg-alive e side))))
      (when (> oos 0) (gg-say e "~D ~A unit~A out of supply." oos (gg-side-name e side :adj)
                              (if (= oos 1) " is" "s are"))))
    (gg-event e :turn side)))

(defun gg-arrivals (e side)
  (dolist (u (gg-engine-units e))
    (when (and (eq (gg-unit-side u) side) (eq (gg-unit-status u) :pending) (<= (gg-unit-arrive u) (gg-engine-turn e)))
      (let ((spots (copy-list (gg-unit-entry u))) (es (gg-enemy-squares e side)))
        (dolist (s (gg-unit-entry u))
          (dolist (n (gg-neighbours s)) (unless (member n spots) (setq spots (append spots (list n))))))
        (let ((spot (find-if (lambda (s) (let ((tr (gg-terrain e s)))
                                           (and tr (not (getf tr :impassable)) (not (gethash s es)) (gg-room-p e s u))))
                             spots)))
          (if spot
              (progn (setf (gg-unit-square u) spot (gg-unit-status u) :map)
                     (gg-changed e)
                     (gg-take e spot side)
                     (gg-say e "~A arrives at ~A." (gg-unit-long u) (gg-place e spot))
                     (gg-event e :arrive (gg-unit-id u)))
              (when (gg-unit-entry u) (gg-say e "~A is delayed." (gg-unit-long u)))))))))

(defun gg-end-phase (e)
  "The side playing is done with this phase: movement -> combat -> the next side (and turn)."
  (unless (gg-engine-over e)
    (if (eq (gg-engine-phase e) :move)
        (progn (setf (gg-engine-phase e) :combat (gg-engine-hit e) nil)
               (gg-event e :phase :combat))
        (progn
          (incf (gg-engine-active e))
          (when (>= (gg-engine-active e) (length (gg-order e)))
            (setf (gg-engine-active e) 0)
            (gg-end-turn e))
          (unless (gg-engine-over e) (gg-begin-player-turn e))))))

(defun gg-end-turn (e)
  (let ((hook (gg-hook e :on-end-turn))) (when hook (funcall hook e)))
  (unless (gg-engine-over e)
    (if (>= (gg-engine-turn e) (gg-turns e))
        (gg-finish e)
        (incf (gg-engine-turn e)))))

;;; ---- combat ---------------------------------------------------------------------------------------------------

(defun gg-can-attack-p (e u)
  (and (gg-alive-p u) (eq (gg-unit-side u) (gg-side e)) (not (gg-unit-attacked u)) (not (gg-supports-p u))
       (> (gg-attack u) 0)
       (let ((hook (gg-hook e :can-attack))) (or (null hook) (funcall hook e u)))))

(defun gg-attackers-for (e target)
  "The units of the side playing that could attack TARGET: those next to it."
  (let ((out nil))
    (dolist (n (gg-neighbours target) (nreverse out))
      (dolist (u (gg-at e n (gg-side e))) (when (gg-can-attack-p e u) (push u out))))))

(defun gg-can-support-p (e u)
  (let ((hook (gg-hook e :can-support))) (or (null hook) (funcall hook e u))))

(defun gg-supporters-for (e target)
  "The artillery (and other supporting units) of the side playing in range of TARGET."
  (remove-if-not (lambda (u) (and (gg-supports-p u) (not (gg-unit-fired u)) (not (gg-unit-attacked u))
                                  (<= (gg-distance (gg-unit-square u) target) (gg-unit-range u)) (gg-can-support-p e u)))
                 (gg-alive e (gg-side e))))

(defun gg-targets (e &optional (viewer (gg-side e)))
  "The enemy squares the side playing could attack now: those where VIEWER (by default the side playing; NIL for
anyone) can see an enemy unit."
  (when (eq (gg-engine-phase e) :combat)
    (let ((out nil))
      (maphash (lambda (s v) (declare (ignore v))
                 (unless (or (member s (gg-engine-hit e))
                             (and viewer (notany (lambda (u) (gg-sees-p e viewer u)) (gg-at e s))))
                   (when (or (gg-attackers-for e s) (gg-supporters-for e s)) (push s out))))
               (gg-enemy-squares e (gg-side e)))
      (sort out #'<))))

(defun gg-crt (e) (or (gg-scenario-crt (gg-engine-scenario e)) *gg-crt*))
(defun gg-columns (e) (car (gg-crt e)))

(defun gg-column (e att dfn)
  "The odds column for ATT against DFN (rounded in the defender's favour), or -1 below the first."
  (let ((r (/ att (max 1 dfn))) (col -1))
    (loop for c in (gg-columns e) for i from 0 do (when (>= r (gg-ratio c)) (setq col i)))
    col))

(defun gg-backing (e target)
  "The defender's supporting units that add their strength against an assault on TARGET: up to the scenario's
DEFENSIVE-FIRE of them in range that haven't fired in defence this turn, the strongest first."
  (let ((n (gg-scenario-defensive-fire (gg-engine-scenario e))))
    (when (and n (> n 0))
      (let ((guns (remove-if-not (lambda (u) (and (not (eq (gg-unit-side u) (gg-side e))) (gg-supports-p u)
                                                  (not (gg-unit-dfired u))
                                                  (<= (gg-distance (gg-unit-square u) target) (gg-unit-range u))
                                                  (gg-can-support-p e u)))
                                 (gg-alive e))))
        (setq guns (sort guns (lambda (a b) (or (> (gg-attack a) (gg-attack b))
                                                (and (= (gg-attack a) (gg-attack b))
                                                     (string< (string (gg-unit-id a)) (string (gg-unit-id b))))))))
        (subseq guns 0 (min n (length guns)))))))

(defun gg-odds (e target attackers &optional guns)
  "The odds of an attack: a plist :att :dfn :col :shifts (a list of (columns . reason)) :final :label :bombard
:backing."
  (let* ((defenders (remove (gg-side e) (gg-at e target) :key #'gg-unit-side))
         (att 0) (shifts nil))
    (dolist (u attackers) (incf att (if (gg-unit-oos u) (/ (gg-attack u) 2) (gg-attack u))))
    (dolist (u guns) (incf att (if (gg-unit-oos u) (/ (gg-attack u) 2) (gg-attack u))))
    (let ((hook (gg-hook e :attack-strength)))
      (when (and hook defenders) (setq att (funcall hook e target attackers guns att))))
    (setq att (floor att))
    (let* ((backing (and attackers (gg-backing e target)))
           (dfn (floor (+ (reduce #'+ (mapcar #'gg-defense defenders))
                          (reduce #'+ (mapcar (lambda (u) (if (gg-unit-oos u) (/ (gg-attack u) 2) (gg-attack u))) backing)))))
           (tr (gg-terrain e target)) (o (gg-objective e target)))
      (when (and tr (/= 0 (getf tr :shift 0))) (push (cons (getf tr :shift) (getf tr :name)) shifts))
      (when (and o (getf o :shift)) (push (cons (getf o :shift) (getf o :works "defences")) shifts))
      (when (and attackers (getf tr :open) (some #'gg-armor-p attackers)
                 (notany (lambda (u) (or (gg-at-p u) (gg-armor-p u))) defenders))
        (push (cons 1 "armour") shifts))
      (setq shifts (nreverse shifts))
      (let ((hook (gg-hook e :combat-shifts)))
        (when hook (setq shifts (append shifts (funcall hook e target attackers guns)))))
      (let* ((col (gg-column e att dfn)) (ncols (length (gg-columns e)))
             (final (if (>= col 0) (max 0 (min (- ncols 1) (+ col (reduce #'+ (mapcar #'car shifts))))) -1)))
        (list :att att :dfn (max 1 dfn) :col col :shifts shifts :final final :bombard (null attackers)
              :backing backing :label (if (>= final 0) (nth final (gg-columns e)) "too low"))))))

(defun gg-outcomes (e final)
  "The results the die could give on column FINAL, as plists."
  (mapcar (lambda (row) (gg-parse-result (nth final row))) (cdr (gg-crt e))))

(defstruct gg-fight target odds roll result (alost 0) (dlost 0) retreats vacated advance stood)

(defun gg-resolve (e target attackers &optional guns roll)
  "Fight it out at TARGET.  Returns a GG-FIGHT."
  (let* ((o (gg-odds e target attackers guns))
         (defenders (remove (gg-side e) (gg-at e target) :key #'gg-unit-side))
         (f (make-gg-fight :target target :odds o)))
    (dolist (u (append attackers defenders)) (setf (gg-unit-seen u) t))
    (dolist (u attackers) (setf (gg-unit-attacked u) t))
    (dolist (u guns) (setf (gg-unit-fired u) t))
    (dolist (u (getf o :backing)) (setf (gg-unit-dfired u) t))
    (push target (gg-engine-hit e))
    (if (or (< (getf o :final) 0) (null defenders))
        (progn (setf (gg-fight-roll f) 0 (gg-fight-result f) (gg-parse-result "-"))
               (gg-say e "~A at ~A: the odds are too low." (if attackers "Attack" "Barrage") (gg-place e target)))
        (let* ((roll (or roll (+ 1 (random 6 (gg-engine-rng e)))))
               (res (copy-list (gg-parse-result (nth (getf o :final) (nth roll (gg-crt e)))))))
          (when (getf o :bombard) (setf (getf res :a) 0 (getf res :ae) nil))   ; artillery alone can't lose
          (setf (gg-fight-roll f) roll (gg-fight-result f) res)
          (setf (gg-fight-dlost f)
                (gg-take-losses e defenders (if (getf res :de) (reduce #'+ (mapcar #'gg-unit-steps defenders)) (getf res :d))))
          (when attackers
            (setf (gg-fight-alost f)
                  (gg-take-losses e attackers (if (getf res :ae) (reduce #'+ (mapcar #'gg-unit-steps attackers)) (getf res :a)))))
          (let ((tr (gg-terrain e target)) (obj (gg-objective e target)))
            (when (and (> (getf res :retreat) 0) (or (getf tr :stand) (getf obj :stand)))
              ;; a city (or a fortress) is held, not given up: a step instead
              (incf (gg-fight-dlost f) (gg-take-losses e defenders 1))
              (setf (gg-fight-stood f) t (getf res :retreat) 0)))
          (when (> (getf res :retreat) 0)
            (let ((from (mapcar #'gg-unit-square (remove-if-not #'gg-alive-p (append attackers guns)))) (stuck nil))
              (dolist (u (remove-if-not #'gg-alive-p defenders))
                (let ((path (gg-retreat e u (getf res :retreat) from)))
                  (push (cons (gg-unit-id u) path) (gg-fight-retreats f))
                  (unless path (push u stuck))))
              (when stuck
                (incf (gg-fight-dlost f) (gg-take-losses e stuck 1))
                (gg-say e "Cut off, they stand and fight."))))
          (gg-changed e)
          (gg-say e "~A at ~A: ~A, rolled ~D: ~A." (if (getf o :bombard) "Barrage" "Attack") (gg-place e target)
                  (getf o :label) roll (getf res :text))
          (when (or (> (gg-fight-dlost f) 0) (> (gg-fight-alost f) 0))
            (gg-say e "~A lose ~D step~:P, ~A ~D." (gg-side-name e (gg-unit-side (car defenders))) (gg-fight-dlost f)
                    (gg-side-name e (gg-side e)) (gg-fight-alost f)))))
    (setf (gg-fight-vacated f) (null (gg-at e target))
          (gg-fight-advance f) (and (gg-fight-vacated f) (remove-if-not #'gg-alive-p attackers)))
    (gg-event e :combat target f)
    f))

(defun gg-take-losses (e units n)
  "Take N steps from UNITS, the strongest first.  Returns the steps taken."
  (let ((taken 0))
    (dotimes (i n)
      (let ((live (remove-if-not #'gg-alive-p units)))
        (unless live (return))
        (let ((u (car (sort (copy-list live)
                            (lambda (a b) (or (> (gg-unit-steps a) (gg-unit-steps b))
                                              (and (= (gg-unit-steps a) (gg-unit-steps b))
                                                   (> (+ (gg-attack a) (gg-defense a)) (+ (gg-attack b) (gg-defense b))))))))))
          (decf (gg-unit-steps u))
          (incf taken)
          (incf (gethash (gg-unit-side u) (gg-engine-lost e)))
          (when (<= (gg-unit-steps u) 0) (gg-eliminate e u)))))
    (when (> taken 0) (gg-changed e))
    taken))

(defun gg-eliminate (e u)
  (let ((where (gg-unit-square u)))
    (setf (gg-unit-status u) :dead)
    (let ((vp (getf (gg-unit-spec u) :vp)))
      (when vp (dolist (en (gg-enemies e (gg-unit-side u))) (incf (gethash en (gg-engine-bonus e)) vp))))
    (gg-event e :die (gg-unit-id u) where)
    (gg-say e "~A ~A." (gg-unit-long u) (gg-get u :fate "is destroyed"))
    (setf (gg-unit-square u) nil)
    (gg-changed e)
    (let ((hook (gg-hook e :on-eliminate))) (when hook (funcall hook e u where)))))

(defun gg-retreat-square (e u from from-squares avoid)
  (let ((ez (gg-enemy-zoc e (gg-unit-side u))) (es (gg-enemy-squares e (gg-unit-side u))) (best nil) (best-score nil))
    (dolist (n (gg-neighbours from) best)
      (when (and (not (member n avoid)) (not (gethash n es)) (gg-enter-cost e u from n)
                 (or (not (gethash n ez)) (gg-at e n (gg-unit-side u))) (gg-room-p e n u))
        (let ((score (+ (* 10 (if from-squares (reduce #'min (mapcar (lambda (f) (gg-distance n f)) from-squares)) 3))
                        (* -3 (getf (gg-terrain e n) :shift 0))
                        (if (gg-supplied-p e (gg-unit-side u) n) 2 0)
                        (random 1.0 (gg-engine-rng e)))))
          (when (or (null best-score) (> score best-score)) (setq best n best-score score)))))))

(defun gg-retreat (e u n from-squares)
  "Retreat U N squares away from FROM-SQUARES.  Returns its path, or NIL if it couldn't (and stays put)."
  (let ((path (list (gg-unit-square u))))
    (dotimes (i n)
      (let ((s (gg-retreat-square e u (car (last path)) from-squares path)))
        (unless s (return-from gg-retreat nil))
        (setq path (append path (list s)))))
    (setf (gg-unit-square u) (car (last path)))
    (gg-changed e)
    (gg-event e :retreat (gg-unit-id u) path)
    path))

(defun gg-advance (e units target)
  "UNITS that won a fight move into the square they took.  Returns those that did."
  (let ((moved nil))
    (dolist (u units)
      (when (and (gg-alive-p u) (gg-room-p e target u) (= 1 (gg-distance (gg-unit-square u) target))
                 (null (remove (gg-unit-side u) (gg-at e target) :key #'gg-unit-side)))
        (let ((from (gg-unit-square u)))
          (setf (gg-unit-square u) target)
          (gg-changed e)
          (push u moved)
          (gg-event e :move (gg-unit-id u) (list from target)))))
    (when moved (gg-take e target (gg-unit-side (car moved))))
    (nreverse moved)))

;;; ---- the score ------------------------------------------------------------------------------------------------

(defun gg-vp (e side)
  "Victory points: objectives held (that SIDE scores), the enemy's lost steps (at the scenario's STEP-VP each) and
the bonus (units destroyed that were worth points)."
  (let ((n 0) (per (gg-scenario-step-vp (gg-engine-scenario e))))
    (maphash (lambda (s o) (when (and (eq (gg-control e s) side) (eq (getf o :for side) side)) (incf n (getf o :vp 1))))
             (gg-engine-objectives e))
    (when (consp per) (setq per (getf per side 0)))
    (dolist (en (gg-enemies e side)) (incf n (* per (gethash en (gg-engine-lost e) 0))))
    (+ n (gethash side (gg-engine-bonus e) 0))))

(defun gg-finish (e &optional winner text)
  "The game is over."
  (setf (gg-engine-over e) t)
  (unless text
    (let ((fn (gg-hook e :victory)))
      (if fn
          (multiple-value-setq (winner text) (funcall fn e))
          (let* ((a (first (gg-side-ids e))) (b (second (gg-side-ids e))) (va (gg-vp e a)) (vb (gg-vp e b)))
            (if (= va vb)
                (setq winner nil text (format nil "A draw, ~D to ~D." va vb))
                (setq winner (if (> va vb) a b)
                      text (format nil "~A ~A victory, ~D VP to ~D." (gg-side-name e winner :adj)
                                   (if (>= (abs (- va vb)) 10) "decisive" "marginal") (max va vb) (min va vb))))))))
  (setf (gg-engine-winner e) winner (gg-engine-result e) text)
  (gg-say e "~A" text)
  (gg-event e :over winner))

;;; ---- what's seen ----------------------------------------------------------------------------------------------

(defun gg-visible (e viewer)
  "The units VIEWER's side can see (a hash table of units), or :ALL without fog of war."
  (if (or (not (gg-scenario-fog (gg-engine-scenario e))) (null viewer))
      :all
      (gg-cached e (list :visible viewer)
                 (lambda ()
                   (let ((out (make-hash-table)) (mine (gg-alive e viewer)))
                     (dolist (u mine) (setf (gethash u out) t))
                     (dolist (u (gg-alive e) out)
                       (unless (eq (gg-unit-side u) viewer)
                         (if (gg-unit-seen u)
                             (setf (gethash u out) t)
                             (let ((los (getf (gg-terrain e (gg-unit-square u)) :los t)))
                               (dolist (v mine)
                                 (let ((d (gg-distance (gg-unit-square u) (gg-unit-square v))))
                                   (when (or (<= d 1) (and los (<= d (gg-spot v))))
                                     (setf (gethash u out) t)
                                     (return)))))))))))))

(defun gg-sees-p (e viewer u) (let ((v (gg-visible e viewer))) (or (eq v :all) (gethash u v))))

;;; ---- the computer player --------------------------------------------------------------------------------------
;;; It plays by the same rules and through the same calls as a person, one action at a time, so the screen can show
;;; each move: GG-AI-NEXT-ACTION returns (:move unit square), (:attack square attackers guns) or (:end).  It sees
;;; only what its side can see, remembering where it last saw each enemy unit.
;;;
;;; Moving, it scores every square each unit can reach: closeness to what it wants (objectives to take or hold),
;;; the terrain, supply, how much enemy strength could reach it, and what it could attack from there.  A side's
;;; posture, :attack or :defend, sets how much each matters.  Fighting, it weighs every attack it could make by its
;;; expected result on the combat table and makes the best one; then it looks again.  SKILL runs from 0 (careless)
;;; to 2 (careful): lower skill adds noise to its judgement and makes it settle for worse odds.

(defstruct gg-ai
  engine side (skill 1.0) posture memory key done fields threat enemy-at goals assign reserved supplied (turns-left 0)
  (rng (make-random-state t)))

(defun gg-make-ai (e side &key (skill 1.0) (random-state (make-random-state t)))
  (let ((ai (make-gg-ai :engine e :side side :skill skill :rng random-state :memory (make-hash-table)
                        :posture (getf (gg-side-spec e side) :posture :attack))))
    (dolist (u (gg-alive e)) (unless (eq (gg-unit-side u) side) (setf (gethash u (gg-ai-memory ai)) (gg-unit-square u))))
    ai))

(defun gg-ai-posture-of (ai u)
  "The unit's posture: its own (:posture in its spec; (:attack 6) means from turn 6), or its side's."
  (let ((p (getf (gg-unit-spec u) :posture)))
    (when (consp p) (setq p (and (>= (gg-engine-turn (gg-ai-engine ai)) (second p)) (first p))))
    (or p (gg-ai-posture ai))))

(defun gg-ai-look (ai)
  (let* ((e (gg-ai-engine ai)) (side (gg-ai-side ai)) (mem (gg-ai-memory ai)))
    (dolist (u (gg-engine-units e))
      (unless (eq (gg-unit-side u) side)
        (cond ((not (gg-alive-p u)) (remhash u mem))
              ((gg-sees-p e side u) (setf (gethash u mem) (gg-unit-square u))))))
    ;; a remembered unit that isn't where we can now see: forget it
    (let ((mine (mapcar #'gg-unit-square (gg-alive e side))) (gone nil))
      (maphash (lambda (u s) (when (and (not (gg-sees-p e side u)) (some (lambda (m) (<= (gg-distance s m) 1)) mine))
                               (push u gone)))
               mem)
      (dolist (u gone) (remhash u mem)))))

(defun gg-ai-enemies (ai)
  "(unit . square) for the enemy units it knows of."
  (let ((l nil)) (maphash (lambda (u s) (push (cons u s) l)) (gg-ai-memory ai)) l))

(defun gg-ai-begin (ai)
  "Work out what this phase needs: the threat to each square, and the goals."
  (let* ((e (gg-ai-engine ai)) (side (gg-ai-side ai)) (enemy (gg-enemy e side))
         (threat (make-hash-table)) (enemy-at (make-hash-table)) (goals nil))
    (gg-ai-look ai)
    (setf (gg-ai-done ai) nil)
    (dolist (p (gg-ai-enemies ai))
      (let ((u (car p)) (s (cdr p)))
        (push u (gethash s enemy-at))
        (if (gg-supports-p u)
            (dolist (x (gg-within s (gg-unit-range u))) (incf (gethash x threat 0) (* 0.7 (gg-attack u))))
            (dolist (x (gg-within s (+ 1 (floor (gg-unit-max-mp u) 1.6)))) (incf (gethash x threat 0) (gg-attack u))))))
    (maphash (lambda (s o)
               (let* ((mine (eq (gg-control e s) side)) (for (getf o :for))
                      (for-me (or (null for) (eq for side))) (for-them (or (null for) (eq for enemy)))
                      (v (getf o :vp 1)))
                 (cond ((and mine for-them) (push (list (list s) v :hold) goals))
                       ((and (not mine) for-them (gg-control e s)) (push (list (list s) v :retake) goals))
                       ((and (not mine) (or for-me for-them)) (push (list (list s) v :take) goals))
                       ((not mine) (push (list (list s) (* v 0.5) :take) goals)))))
             (gg-engine-objectives e))
    ;; enemy units worth hunting down (worth 4 VP or more): where they were last seen
    (dolist (p (gg-ai-enemies ai))
      (let ((vp (getf (gg-unit-spec (car p)) :vp 0)))
        (when (and (>= vp 4) (> (gg-unit-max-mp (car p)) 0)) (push (list (list (cdr p)) vp :hunt) goals))))
    (setf (gg-ai-threat ai) threat (gg-ai-enemy-at ai) enemy-at (gg-ai-goals ai) goals
          (gg-ai-assign ai) (make-hash-table) (gg-ai-fields ai) (make-hash-table :test #'equal))
    (when (eq (gg-engine-phase e) :move) (gg-ai-garrisons ai))
    (let ((reserved nil))
      (maphash (lambda (u s) (unless (eql (gg-unit-square u) s) (push s reserved))) (gg-ai-assign ai))
      (setf (gg-ai-reserved ai) reserved))
    (setf (gg-ai-supplied ai) (gg-supplied e side) (gg-ai-turns-left ai) (- (gg-turns e) (gg-engine-turn e)))))

(defun gg-ai-garrisons (ai)
  "Before moving, choose the best units in reach to hold each objective, the most valuable first."
  (let* ((e (gg-ai-engine ai))
         (holds (sort (loop for g in (gg-ai-goals ai) when (eq (third g) :hold) collect (cons (second g) (car (first g))))
                      #'> :key #'car))
         (line (remove-if (lambda (u) (or (gg-supports-p u) (<= (gg-attack-full u) 0))) (gg-alive e (gg-ai-side ai))))
         (parents (make-hash-table)))
    (dolist (u line) (setf (gethash u parents) (nth-value 1 (gg-reachable e u))))
    (dolist (hv holds)
      (let* ((value (car hv)) (s (cdr hv)) (danger (gethash s (gg-ai-threat ai) 0))
             (need (max (+ 3 (* value 1.2)) (* danger 0.45))) (have 0) (room (gg-stack-at e s)))
        (unless (and (< value 3) (= danger 0))
          (let ((cands (remove-if-not (lambda (u) (and (not (gethash u (gg-ai-assign ai)))
                                                       (or (eql (gg-unit-square u) s)
                                                           (nth-value 1 (gethash s (gethash u parents))))))
                                      line)))
            (setq cands (sort cands (lambda (a b)
                                      (let ((ka (list (- (gg-defense a)) (if (eql (gg-unit-square a) s) 0 1) (gg-distance (gg-unit-square a) s)))
                                            (kb (list (- (gg-defense b)) (if (eql (gg-unit-square b) s) 0 1) (gg-distance (gg-unit-square b) s))))
                                        (%gg-list< ka kb)))))
            (dolist (u cands)
              (when (or (>= have need) (< room (gg-stack u))) (return))
              (setf (gethash u (gg-ai-assign ai)) s)
              (incf have (gg-defense u))
              (decf room (gg-stack u)))))))))

(defun %gg-list< (a b)
  (loop for x in a for y in b do (cond ((< x y) (return t)) ((> x y) (return nil))) finally (return nil)))

(defun gg-ai-field (ai squares mclass)
  "Movement cost from every square to the nearest of SQUARES for a unit of MCLASS, ignoring other units."
  (let ((key (list squares mclass)) (e (gg-ai-engine ai)))
    (or (gethash key (gg-ai-fields ai))
        (let ((dist (make-hash-table)) (heap (make-gg-heap)))
          (dolist (s squares) (when (gg-on-map-p e s) (setf (gethash s dist) 0) (gg-heap-push heap 0 s)))
          (loop (multiple-value-bind (c s) (gg-heap-pop heap)
                  (unless c (return))
                  (when (<= c (gethash s dist))
                    (dolist (n (gg-neighbours s))
                      (when (gg-on-map-p e n)
                        (let ((k (gg-enter-cost e nil n s mclass)))
                          (when (and k (< (+ c k) (gethash n dist 100000)))
                            (setf (gethash n dist) (+ c k))
                            (gg-heap-push heap (+ c k) n))))))))
          (setf (gethash key (gg-ai-fields ai)) dist)))))

(defun gg-ai-next-action (ai)
  "What the computer does next: (:move unit square), (:attack square attackers guns) or (:end)."
  (let ((e (gg-ai-engine ai)))
    (if (or (gg-engine-over e) (not (eq (gg-side e) (gg-ai-side ai))))
        (list :end)
        (let ((key (list (gg-engine-turn e) (gg-side e) (gg-engine-phase e))))
          (unless (equal key (gg-ai-key ai))
            (setf (gg-ai-key ai) key)
            (gg-ai-begin ai))
          (if (gg-moving-p e) (gg-ai-next-move ai) (gg-ai-next-attack ai))))))

(defun gg-ai-order (ai)
  "The units still to move: any standing on a square a garrison is coming to, then line units nearest the enemy
first, then artillery and headquarters."
  (let* ((e (gg-ai-engine ai))
         (units (remove-if (lambda (u) (or (member u (gg-ai-done ai)) (<= (gg-unit-mp u) 0))) (gg-alive e (gg-ai-side ai))))
         (last-seen (mapcar #'cdr (gg-ai-enemies ai)))
         (holds (loop for g in (gg-ai-goals ai) when (eq (third g) :hold) collect (car (first g)))))
    (flet ((near (u) (reduce #'min (mapcar (lambda (s) (gg-distance (gg-unit-square u) s)) last-seen) :initial-value 99))
           (rank (u) (cond ((and (member (gg-unit-square u) holds) (> (gg-stack u) 0)
                                 (not (eql (gethash u (gg-ai-assign ai)) (gg-unit-square u))))
                            0)
                           ((or (gg-supports-p u) (<= (gg-attack-full u) 0)) 2)
                           (t 1))))
      (stable-sort units (lambda (a b) (%gg-list< (list (rank a) (near a)) (list (rank b) (near b))))))))

(defun gg-ai-next-move (ai)
  (dolist (u (gg-ai-order ai) (list :end))
    (push u (gg-ai-done ai))
    (let ((dest (gg-ai-best-square ai u)))
      (when (and dest (not (eql dest (gg-unit-square u)))) (return (list :move u dest))))))

(defun gg-ai-best-square (ai u)
  (let* ((reach (gg-reachable (gg-ai-engine ai) u)) (best nil) (best-score nil)
         (noise (* (- 2.0 (gg-ai-skill ai)) 1.5)) (cands (list (gg-unit-square u))))
    (maphash (lambda (s v) (declare (ignore v)) (push s cands)) reach)
    (dolist (s cands best)
      (let ((sc (+ (gg-ai-score ai u s) (if (> noise 0) (random noise (gg-ai-rng ai)) 0))))
        (when (or (null best-score) (> sc best-score)) (setq best s best-score sc))))))

(defun gg-ai-stack-defense (ai u s)
  (+ (gg-defense u) (reduce #'+ (mapcar #'gg-defense (remove u (gg-at (gg-ai-engine ai) s (gg-ai-side ai)))))))

(defun gg-ai-score (ai u s)
  "How good square S is for unit U to end its move in."
  (let* ((e (gg-ai-engine ai)) (attack (eq (gg-ai-posture-of ai u) :attack)) (tr (gg-terrain e s))
         (shift (getf tr :shift 0)) (sc 0.0) (assigned (gethash u (gg-ai-assign ai))))
    ;; goals
    (dolist (g (gg-ai-goals ai))
      (destructuring-bind (squares value kind) g
        (let ((d (gethash s (gg-ai-field ai squares (gg-move-class u)))))
          (when d
            (case kind
              (:take (incf sc (/ (* value (if attack 3.0 1.2)) (+ 1 (/ d 2)))))
              (:retake (incf sc (/ (* value 3.0) (+ 1 (/ d 2))))
                       (when (and (<= d 1) (> (gg-attack u) 0)) (incf sc (* value 0.8))))
              (:hunt (when (and attack (> (gg-attack u) 0))
                       (incf sc (/ (* value 1.5) (+ 1 (/ (max 0 (- d (gg-unit-range u))) 2))))))
              (:hold
               (let ((h0 (car squares)))
                 (cond ((eql assigned h0) (incf sc (if (= d 0) 60 (/ 30.0 (+ 1 d)))))
                       (assigned)
                       (t (let* ((danger (gethash h0 (gg-ai-threat ai) 0)) (need (max (+ 3 (* value 1.2)) (* danger 0.45)))
                                 (have (reduce #'+ (mapcar #'gg-defense
                                                           (remove-if (lambda (x) (or (eq x u) (gg-supports-p x)))
                                                                      (gg-at e h0 (gg-ai-side ai))))))
                                 (rear (or (gg-supports-p u) (<= (gg-attack-full u) 0)))
                                 (short (if rear 0 (/ (max 0.0 (- need have)) need))))
                            (unless (and rear (= d 0))
                              (if (= d 0)
                                  (incf sc (* value (if attack 1.5 3) (min 1.0 (+ short 0.2))))
                                  (incf sc (/ (* value (if attack 0.3 1.0) (+ 0.3 short)) (+ 1 d)))))))))))))))
    ;; make way for a garrison on its way
    (when (and (member s (gg-ai-reserved ai)) (not (eql assigned s))) (decf sc 30))
    ;; terrain and supply
    (decf sc (* shift (if attack 1.2 2.5)))
    (unless (or (eq (gg-ai-supplied ai) :all) (gethash s (gg-ai-supplied ai))) (decf sc 6))
    ;; danger: enemy strength that could hit this square, against the stack
    (let ((threat (gethash s (gg-ai-threat ai) 0)))
      (when (> threat 0)
        (let* ((dfn (* (gg-ai-stack-defense ai u s) (+ 1 (* 0.5 (- shift))))) (ratio (/ (* threat 0.5) (max 1 dfn))))
          (when (> ratio 1.5)
            (decf sc (* (- ratio 1.5) (if attack 2 4) (gg-unit-steps u)
                        (/ (getf (gg-unit-spec u) :vp (gg-unit-steps u)) (gg-unit-steps u)))))))
      ;; contact
      (let ((adj (loop for n in (gg-neighbours s) append (gethash n (gg-ai-enemy-at ai)))))
        (cond ((gg-supports-p u)
               (incf sc (* 1.5 (min 4 (count-if (lambda (p) (<= (gg-distance s (cdr p)) (gg-unit-range u))) (gg-ai-enemies ai)))))
               (dolist (g (gg-ai-goals ai))
                 (when (and (eq (third g) :hold) (<= (gg-distance s (car (first g))) (gg-unit-range u)))
                   (incf sc (* (min (second g) 12) (if attack 0.2 0.6)))))
               (when adj (decf sc 12))
               (decf sc (* threat 0.05)))
              ((eq (gg-unit-kind u) :hq)
               (decf sc (* threat 0.3))
               (when adj (decf sc 15)))
              (adj
               (let ((weak (reduce #'min (loop for n in (gg-neighbours s)
                                               when (gethash n (gg-ai-enemy-at ai))
                                                 collect (reduce #'+ (mapcar #'gg-defense (gethash n (gg-ai-enemy-at ai))))))))
                 (incf sc (if attack (+ 3 (* 0.6 (max 0 (- (gg-attack u) weak)))) 0.5)))))))
    ;; stay where you are, all else equal
    (when (eql s (gg-unit-square u)) (incf sc 0.3))
    (let ((hook (gg-hook e :ai-score))) (when hook (setq sc (funcall hook ai u s sc))))
    sc))

(defun gg-ai-expected (ai target attackers guns)
  "What an attack is worth on average: (values worth odds)."
  (let* ((e (gg-ai-engine ai)) (side (gg-ai-side ai)) (o (gg-odds e target attackers guns)))
    (if (< (getf o :final) 0)
        (values -99 o)
        (let* ((defenders (remove side (gg-at e target) :key #'gg-unit-side))
               (dsteps (reduce #'+ (mapcar #'gg-unit-steps defenders)))
               (asteps (reduce #'+ (mapcar #'gg-unit-steps attackers)))
               (obj (gg-objective e target)) (objv 0))
          (when obj
            (setq objv (getf obj :vp 1))
            (let ((enemy-scores (not (eq (getf obj :for (gg-enemy e side)) side))))
              (cond ((and enemy-scores (eq (gg-control e target) side)) (setq objv (* objv 0.4)))
                    ((and enemy-scores (gg-control e target))
                     (setq objv (* objv 2 (if (< (- (gg-turns e) (gg-engine-turn e)) 3) 1.5 1)))))))
          (let* ((worth (reduce #'+ (mapcar (lambda (x) (getf (gg-unit-spec x) :vp (gg-unit-steps x))) defenders)))
                 (dval (+ (/ worth (max 1 dsteps)) (* 0.1 (/ (reduce #'+ (mapcar #'gg-attack defenders)) (max 1 dsteps)))))
                 (all (append attackers guns))
                 (bold (>= (* 2 (count-if (lambda (x) (eq (gg-ai-posture-of ai x) :attack)) all)) (length all)))
                 (aval (if bold 1.0 1.4)) (total 0.0) (outcomes (gg-outcomes e (getf o :final))))
            (dolist (res outcomes)
              (let* ((dl (if (getf res :de) dsteps (min (getf res :d) dsteps)))
                     (al (cond ((getf o :bombard) 0) ((getf res :ae) asteps) (t (min (getf res :a) asteps))))
                     (v (- (* dl dval) (* al aval))))
                (cond ((and (> (getf res :retreat) 0) (< dl dsteps)) (incf v (+ 0.6 (if attackers (* objv 0.8) 0))))
                      ((and (>= dl dsteps) attackers) (incf v objv)))
                (incf total v)))
            (values (/ total (length outcomes)) o))))))

(defun gg-ai-next-attack (ai)
  (let* ((e (gg-ai-engine ai)) (caution (* (- 1.0 (gg-ai-skill ai)) 0.3)) (best nil) (best-score nil))
    (dolist (target (gg-targets e))
      (let ((att (sort (copy-list (gg-attackers-for e target)) #'> :key #'gg-attack))
            (sup (sort (copy-list (gg-supporters-for e target)) #'> :key #'gg-attack)))
        (loop for k from 0 to (length att)
              do (loop for j from 0 to (length sup)
                       do (unless (and (= k 0) (= j 0))
                            (let ((a (subseq att 0 k)) (s (subseq sup 0 j)))
                              (multiple-value-bind (v o) (gg-ai-expected ai target a s)
                                (when (>= (getf o :final) 0)
                                  (let* ((all (append a s))
                                         (bold (>= (* 2 (count-if (lambda (x) (eq (gg-ai-posture-of ai x) :attack)) all)) (length all)))
                                         (score (- v (+ (* 0.12 k) (* 0.08 j) (if (= k 0) 0.1 0))
                                                   (if (> (gg-ai-skill ai) 2) 0 (random (+ 0.001 (* (- 2 (gg-ai-skill ai)) 0.15)) (gg-ai-rng ai)))
                                                   (if bold 0.15 0.35) caution)))
                                    (when (or (null best-score) (> score best-score))
                                      (setq best (list :attack target a s) best-score score)))))))))))
    (if (and best (> best-score 0)) best (list :end))))

(defun gg-ai-choose-advance (ai fight)
  "Which of the units that may advance into a won square should."
  (let* ((e (gg-ai-engine ai)) (side (gg-ai-side ai))
         (holds (let ((l nil))
                  (maphash (lambda (s o) (when (and (eq (gg-control e s) side) (not (eq (getf o :for (gg-enemy e side)) side)))
                                           (push s l)))
                           (gg-engine-objectives e))
                  l))
         (cands (remove-if (lambda (u) (or (not (gg-alive-p u)) (member (gg-unit-square u) holds))) (gg-fight-advance fight)))
         (target (gg-fight-target fight)))
    (when cands
      (let ((want (cond ((or (gg-objective e target) (< (getf (gg-terrain e target) :shift 0) 0)) (gg-stack-at e target))
                        ((notany (lambda (u) (eq (gg-ai-posture-of ai u) :attack)) cands) 0)
                        (t 1))))
        (setq cands (sort (copy-list cands) #'> :key #'gg-defense))
        (subseq cands 0 (min want (length cands)))))))

(defun gg-ai-act (ai)
  "Do the computer's next action.  Returns it: (:move unit square), (:attack square attackers guns fight) or
(:end), after ending the phase."
  (let* ((e (gg-ai-engine ai)) (a (gg-ai-next-action ai)))
    (case (car a)
      (:move (gg-move e (second a) (third a)) a)
      (:attack (let ((f (gg-resolve e (second a) (third a) (fourth a))))
                 (when (gg-fight-vacated f) (gg-advance e (gg-ai-choose-advance ai f) (second a)))
                 (append a (list f))))
      (t (gg-end-phase e) a))))

(defun gg-play-out (e ais &optional (limit 5000))
  "Play E to the end with the computer players AIS (one per side).  Returns the winner."
  (loop repeat limit
        until (gg-engine-over e)
        do (gg-ai-act (find (gg-side e) ais :key #'gg-ai-side)))
  (gg-engine-winner e))
