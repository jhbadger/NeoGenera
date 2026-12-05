;;;; 87-grognard-nightspire.lisp -- Nightspire: the storming of the Witch-King's citadel.  A fantasy Grognard
;;;; scenario, after the one of the same name in the Python Grognard but on squares and with rules of its own.
;;;;
;;;; For three hundred years Malgrith the Witch-King has ruled the Ash Wastes from Nightspire.  Now his horde is over
;;;; the Greywater and on the road to Aldermere, and the men of Aldermere, the elves of Silverwood and the dwarves of
;;;; Ironhold march the other way to end him.
;;;;
;;;; Heroes are officers, as Morgan is at Cowpens: they don't fight alone and don't count for stacking, but an attack
;;;; made from a hero's square gains columns, a square a hero defends is harder to take, each turn a hero rallies a
;;;; worn unit of their own people nearby, and when a hero falls their people lose heart.  Three of the Dark Host's
;;;; heroes are sorcerers, who cast a spell at the start of each of its turns: Sheep, Bolt or Raise.

(in-package :grognard)

(defparameter *nightspire-threshold* 12 "The Alliance must finish this far ahead on points to win (without taking Nightspire).")
(defparameter *nightspire-spell-range* 3 "How far a sorcerer's spells reach.")
(defparameter *nightspire-sheep-held* 2 "How many sheep a sorcerer can keep enchanted at once.")

(defparameter *nightspire-heroes*
  '((:aldric . :men) (:elowen . :elves) (:brokk . :dwarves) (:malgrith . :all) (:uzgar . :orcs) (:vesska . :orcs)
    (:morrowgast . :dead))
  "Each hero and the people they lead (and who lose heart if they fall).")

(defun nightspire-night-p (e) (= 0 (mod (grog-engine-turn e) 4)))

(defun nightspire-turn-name (turn)
  "Three days of dawn, day, dusk and night."
  (values (format nil "Day ~D" (ceiling turn 4)) (nth (mod (- turn 1) 4) '("Dawn" "Day" "Dusk" "Night"))))

(defun %ns-people (u) (grog-get u :people))

(defun %ns-sheep-table (e)
  (or (grog-flag e :sheep) (setf (grog-flag e :sheep) (make-hash-table))))

(defun nightspire-sheep-p (e u) (and (gethash (grog-unit-id u) (%ns-sheep-table e)) t))

(defun %ns-hero-p (u) (assoc (grog-unit-id u) *nightspire-heroes*))

(defun %ns-able-hero-p (e u)
  "A hero alive and themselves (not a sheep)."
  (and (%ns-hero-p u) (grog-alive-p u) (not (nightspire-sheep-p e u))))

(defun %ns-leads-p (hero u)
  "Whether HERO leads unit U's people."
  (let ((p (cdr (%ns-hero-p hero))))
    (or (eq p :all) (eq p (%ns-people u)))))

(defun %ns-fallen (e) (grog-flag e :fallen))

(defun %ns-who (u) "A hero's name in the log: Aldric, Vesska..." (grog-get u :short (grog-unit-long u)))

;;; ---- sheep ----------------------------------------------------------------------------------------------------

(defun nightspire-ensheep (e u caster)
  "Turn U into a sheep, CASTER's spell: it can't fight, defends 1, moves 3, and is worth 2 to the Dark Host dead
(4 if a hero)."
  (setf (gethash (grog-unit-id u) (%ns-sheep-table e))
        (list (grog-unit-id caster) (grog-unit-spec u) (grog-unit-type u) (grog-unit-kind u) (grog-unit-long u)
              (grog-unit-range u) (grog-unit-max-mp u)))
  (setf (grog-unit-spec u) (append (list :a 0 :d 1 :ra nil :rd nil :m 3 :vp (if (%ns-hero-p u) 4 2)) (grog-unit-spec u))
        (grog-unit-type u) (cdr (assoc :sheep (grog-engine-types e)))
        (grog-unit-kind u) :sheep
        (grog-unit-long u) (format nil "~A, now a sheep" (grog-unit-long u))
        (grog-unit-range u) 0 (grog-unit-max-mp u) 3 (grog-unit-mp u) (min (grog-unit-mp u) 3))
  (grog-changed e))

(defun nightspire-unsheep (e u)
  "U is itself again."
  (let ((old (gethash (grog-unit-id u) (%ns-sheep-table e))))
    (when old
      (destructuring-bind (caster spec type kind long range mp) old
        (declare (ignore caster))
        (setf (grog-unit-spec u) spec (grog-unit-type u) type (grog-unit-kind u) kind (grog-unit-long u) long
              (grog-unit-range u) range (grog-unit-max-mp u) mp))
      (remhash (grog-unit-id u) (%ns-sheep-table e))
      (grog-changed e))))

(defun %ns-sheep-of (e caster)
  "The units CASTER holds as sheep."
  (let ((out nil))
    (maphash (lambda (id v) (when (eq (car v) (grog-unit-id caster)) (push (grog-unit e id) out))) (%ns-sheep-table e))
    out))

;;; ---- spells ---------------------------------------------------------------------------------------------------

(defun %ns-roll (e) (+ 1 (random 6 (grog-engine-rng e))))

(defun %ns-worth (e u)
  "How much the Dark Host would like a spell to land on U."
  (+ (if (%ns-hero-p u) 12 0) (* (grog-unit-steps u) (+ (grog-attack u) (grog-defense u))) (if (nightspire-sheep-p e u) -100 0)))

(defun %ns-targets (e caster)
  "Alliance units the Dark Host can see within reach of CASTER, the most worth enchanting first."
  (sort (remove-if-not (lambda (u) (and (grog-sees-p e :dh u) (not (nightspire-sheep-p e u))
                                        (<= (grog-distance (grog-unit-square u) (grog-unit-square caster)) *nightspire-spell-range*)))
                       (grog-alive e :al))
        #'> :key (lambda (u) (%ns-worth e u))))

(defun %ns-warded-p (e u)
  "Lady Elowen within 2 squares of U (or U herself) makes the sheep spell harder."
  (let ((el (grog-unit e :elowen)))
    (and el (%ns-able-hero-p e el) (<= (grog-distance (grog-unit-square el) (grog-unit-square u)) 2))))

(defun nightspire-cast-sheep (e caster u)
  (let ((need (+ (grog-get caster :sheep 4) (if (%ns-warded-p e u) 1 0))) (roll (%ns-roll e)))
    (if (>= roll need)
        (progn (grog-say e "~A casts Sheep on ~A (rolled ~D): baa." (%ns-who caster) (grog-unit-long u) roll)
               (nightspire-ensheep e u caster))
        (grog-say e "~A casts Sheep on ~A (rolled ~D, needed ~D): it fails~:[~;, Elowen's ward holds~]."
                  (%ns-who caster) (grog-unit-long u) roll need (%ns-warded-p e u)))
    (grog-event e :spell (grog-unit-id caster) :sheep (grog-unit-id u))))

(defun nightspire-cast-bolt (e caster u)
  (let ((need (grog-get caster :bolt 4)) (roll (%ns-roll e)))
    (if (>= roll need)
        (progn (grog-say e "~A hurls a bolt at ~A (rolled ~D)." (%ns-who caster) (grog-unit-long u) roll)
               (grog-take-losses e (list u) 1))
        (grog-say e "~A hurls a bolt at ~A (rolled ~D): it goes wide." (%ns-who caster) (grog-unit-long u) roll))
    (grog-event e :spell (grog-unit-id caster) :bolt (grog-unit-id u))))

(defun nightspire-cast-raise (e caster)
  "Raise a band of skeletons next to CASTER, if one is in the ground and there is room.  Returns T if it did."
  (let ((band (find-if (lambda (u) (and (getf (grog-unit-spec u) :risen) (not (grog-alive-p u)))) (grog-engine-units e)))
        (es (grog-enemy-squares e :dh)))
    (when band
      (let ((spot (find-if (lambda (s) (let ((tr (grog-terrain e s)))
                                         (and tr (not (getf tr :impassable)) (not (gethash s es)) (grog-room-p e s band))))
                           (cons (grog-unit-square caster) (grog-neighbours (grog-unit-square caster))))))
        (when spot
          (setf (grog-unit-square band) spot (grog-unit-status band) :map (grog-unit-steps band) (grog-unit-max-steps band))
          (grog-changed e)
          (grog-say e "~A raises the dead: ~A stand up at ~A." (%ns-who caster) (grog-unit-long band) (grog-place e spot))
          (grog-event e :spell (grog-unit-id caster) :raise (grog-unit-id band))
          t)))))

(defparameter *nightspire-spell-cost* '(:sheep 3 :raise 2 :bolt 1) "Power each spell takes.")
(defparameter *nightspire-power-max* 3 "The most power a sorcerer can gather.")

(defun nightspire-power (e u)
  "Power U has gathered for spells."
  (let ((h (or (grog-flag e :power) (setf (grog-flag e :power) (make-hash-table)))))
    (gethash (grog-unit-id u) h (grog-get u :power 2))))

(defun (setf nightspire-power) (n e u)
  (setf (gethash (grog-unit-id u) (or (grog-flag e :power) (setf (grog-flag e :power) (make-hash-table)))) n))

(defun nightspire-spells (e)
  "At the start of the Dark Host's turn each sorcerer gathers a point of power (up to 3) and may spend it: Morrowgast
raises the dead (2) if there are bones to raise, else throws a bolt (1); the others save for Sheep (3), the most
dangerous enemy in reach, while they hold fewer than two sheep, and throw bolts when they hold two."
  (dolist (id '(:malgrith :vesska :morrowgast))
    (let ((c (grog-unit e id)))
      (when (and c (grog-alive-p c))
        (setf (nightspire-power e c) (min *nightspire-power-max* (+ 1 (nightspire-power e c))))
        (let* ((spells (grog-get c :spells)) (power (nightspire-power e c)) (targets (%ns-targets e c))
               (bolt-targets (remove-if #'%ns-hero-p targets))
               (spell (cond ((and (member :raise spells) (>= power 2) (nightspire-cast-raise e c)) :raise)
                            ((and (member :sheep spells) targets (< (length (%ns-sheep-of e c)) *nightspire-sheep-held*))
                             (when (>= power 3) (nightspire-cast-sheep e c (car targets)) :sheep))
                            ((and (member :bolt spells) bolt-targets (>= power 1))
                             (nightspire-cast-bolt e c (car bolt-targets)) :bolt))))
          (when spell (decf (nightspire-power e c) (getf *nightspire-spell-cost* spell))))))))

;;; ---- the turn -------------------------------------------------------------------------------------------------

(defun nightspire-rally (e side)
  "Each hero of SIDE restores a step to one worn unit of their own people within 2 squares, not next to an enemy."
  (let ((es (grog-enemy-squares e side)))
    (dolist (h (grog-alive e side))
      (when (%ns-able-hero-p e h)
        (let ((u (find-if (lambda (u) (and (not (eq u h)) (not (%ns-hero-p u)) (not (nightspire-sheep-p e u)) (%ns-leads-p h u)
                                           (< (grog-unit-steps u) (grog-unit-max-steps u))
                                           (<= (grog-distance (grog-unit-square u) (grog-unit-square h)) 2)
                                           (notany (lambda (n) (gethash n es)) (grog-neighbours (grog-unit-square u)))))
                          (sort (grog-alive e side) #'> :key #'grog-attack))))
          (when u
            (incf (grog-unit-steps u))
            (grog-changed e)
            (grog-say e "~A rallies ~A." (%ns-who h) (grog-unit-long u))))))))

(defun nightspire-on-turn (e side)
  (let ((turn (grog-engine-turn e)))
    (when (and (= 1 (mod turn 4)) (eq side :al))
      (grog-say e "~A dawns." (nightspire-turn-name turn)))
    (when (and (nightspire-night-p e) (eq side :al))
      (grog-say e "Night falls. Only the elves see beyond the next square, and the dead walk with a will."))
    (nightspire-rally e side)
    (if (eq side :al)
        (let ((el (grog-unit e :elowen)))
          (when (= turn 1) (grog-say e "The Alliance marches east from Aldermere. The dwarves of Ironhold are a day behind."))
          (when (and el (%ns-able-hero-p e el))
            (dolist (u (grog-alive e :al))
              (when (and (nightspire-sheep-p e u) (<= (grog-distance (grog-unit-square u) (grog-unit-square el)) 1))
                (nightspire-unsheep e u)
                (grog-say e "Lady Elowen sings the spell from ~A." (grog-unit-long u))))))
        (progn
          (when (= turn 1) (grog-say e "In Nightspire the Witch-King wakes. The horde on the Greywater turns to meet the Alliance."))
          (nightspire-spells e)))))

(defun nightspire-on-eliminate (e u where)
  (declare (ignore where))
  (let ((hero (%ns-hero-p u)))
    (when (nightspire-sheep-p e u)
      (remhash (grog-unit-id u) (%ns-sheep-table e)))
    (when hero
      (unless (eq (grog-unit-id u) :vesska) (push (cdr hero) (grog-flag e :fallen)))
      (case (grog-unit-id u)
        (:malgrith (grog-say e "The Witch-King is destroyed! A cry goes up from the Ash Wastes, and the Dark Host falters."))
        (:aldric (grog-say e "Prince Aldric has fallen. The men of Aldermere lose heart."))
        (:elowen (grog-say e "Lady Elowen is slain. The elves sing no more."))
        (:brokk (grog-say e "Brokk Stonehelm is dead. The dwarves fight on, grimly."))
        (:uzgar (grog-say e "Uzgar the warlord is down. The orcs waver."))
        (:morrowgast (grog-say e "Morrowgast the lich crumbles. The dead lose their master."))
        (:vesska (grog-say e "Vesska the hag is no more.")))
      ;; a sorcerer's spells die with them
      (dolist (s (%ns-sheep-of e u))
        (when (grog-alive-p s)
          (nightspire-unsheep e s)
          (grog-say e "~A is itself again." (grog-unit-long s)))))))

(defun nightspire-on-end-turn (e)
  "Holding Nightspire wins the Alliance the war at once, and Aldermere the Dark Host."
  (cond ((eq (grog-control e (grog-parse "1806")) :al)
         (grog-finish e :al (format nil "Alliance victory: Nightspire has fallen and the Witch-King's reign is ended. Alliance ~D VP, Dark Host ~D."
                                    (grog-vp e :al) (grog-vp e :dh))))
        ((eq (grog-control e (grog-parse "0106")) :dh)
         (grog-finish e :dh (format nil "Dark Host victory: Aldermere burns, and the Alliance is broken. Dark Host ~D VP, Alliance ~D."
                                    (grog-vp e :dh) (grog-vp e :al))))))

(defun nightspire-victory (e)
  "At the end, short of Nightspire falling: the Alliance has come to end the Witch-King, and must finish well ahead."
  (let* ((al (grog-vp e :al)) (dh (grog-vp e :dh)) (m (- al dh)) (th *nightspire-threshold*)
         (score (format nil "Alliance ~D VP, Dark Host ~D." al dh)))
    (cond ((>= m (+ th 10))
           (values :al (format nil "Alliance victory. ~A The Dark Host is destroyed in the field; the Witch-King is alone in his tower." score)))
          ((>= m th)
           (values :al (format nil "Alliance marginal victory. ~A The horde is broken, though Nightspire still stands." score)))
          ((> m (- th 10))
           (values :dh (format nil "Dark Host marginal victory. ~A Nightspire stands, and the Witch-King will come again." score)))
          (t (values :dh (format nil "Dark Host victory. ~A The Alliance limps home, and the horde follows." score))))))

;;; ---- combat ---------------------------------------------------------------------------------------------------

(defun nightspire-combat-shifts (e target attackers guns)
  "Heroes lead attacks from their square and stiffen the square they stand in; Brokk and the siege engine are
worth a column against walls; the dead gain a column at night; a people whose hero has fallen lose one."
  (let* ((side (grog-side e)) (out nil) (squares (remove-duplicates (mapcar #'grog-unit-square attackers)))
         (walls (<= (getf (grog-terrain e target) :shift 0) -2)) (fallen (%ns-fallen e)))
    (when attackers
      (let ((best nil))
        (dolist (h (grog-alive e side))
          (when (and (%ns-able-hero-p e h) (member (grog-unit-square h) squares)
                     (some (lambda (u) (%ns-leads-p h u)) attackers)
                     (or (null best) (> (grog-get h :lead 1) (grog-get best :lead 1))))
            (setq best h)))
        (when best (push (cons (grog-get best :lead 1) (format nil "~A leads" (%ns-who best))) out)))
      (when walls
        (let ((brokk (grog-unit e :brokk)))
          (when (and brokk (%ns-able-hero-p e brokk) (member (grog-unit-square brokk) squares))
            (push (cons 1 "Brokk knows walls") out)))
        (when (some (lambda (u) (eq (grog-unit-kind u) :engine)) (append attackers guns))
          (push (cons 1 "siege engine") out)))
      (when (and (nightspire-night-p e) (some (lambda (u) (eq (%ns-people u) :dead)) attackers))
        (push (cons 1 "the dead at night") out))
      (cond ((and (eq side :dh) (member :all fallen)) (push (cons -1 "the Witch-King is dead") out))
            ((some (lambda (u) (member (%ns-people u) fallen)) attackers)
             (push (cons -1 "their hero has fallen") out))))
    ;; a hero in the square attacked
    (let ((best nil))
      (dolist (h (grog-at e target))
        (when (and (not (eq (grog-unit-side h) side)) (%ns-able-hero-p e h)
                   (or (null best) (> (grog-get h :lead 1) (grog-get best :lead 1))))
          (setq best h)))
      (when best (push (cons (- (grog-get best :lead 1)) (format nil "~A defends" (%ns-who best))) out)))
    (nreverse out)))

(defun nightspire-can-support (e u)
  "Sheep don't shoot."
  (not (nightspire-sheep-p e u)))

;;; ---- movement and sight ---------------------------------------------------------------------------------------

(defun nightspire-enter-cost (e u a b cost)
  "Elves go through Silverwood, and dwarves through the Ironhills, as if it were open ground."
  (let ((id (grog-terrain-id e b)) (p (and u (%ns-people u))))
    (if (or (and (eq id :silverwood) (eq p :elves)) (and (eq id :ironhills) (eq p :dwarves)))
        (min cost (if (and (grog-diagonal-p a b) (not (grog-road e a b))) 1.5 1))
        cost)))

(defun nightspire-spot (e u)
  "At night only elves see beyond the next square."
  (if (nightspire-night-p e)
      (if (eq (%ns-people u) :elves) 2 1)
      (grog-spot u)))

(defun nightspire-unit-notes (e u)
  (let ((hero (%ns-hero-p u)) (old (gethash (grog-unit-id u) (%ns-sheep-table e))))
    (append
     (when old
       (list (format nil "A sheep, by ~A's spell: it can't fight. Next to Lady Elowen at the start of the Alliance turn, or with ~A dead, it is itself again."
                     (%ns-who (grog-unit e (car old))) (%ns-who (grog-unit e (car old))))))
     (when (and hero (not old))
       (list (format nil "A hero: leads attacks made from this square (+~D column~:P), and the square is ~D harder to take. Rallies a step of ~A within 2 each turn."
                     (grog-get u :lead 1) (grog-get u :lead 1)
                     (case (cdr hero) (:all "any of the Host") (:men "the men") (:elves "the elves") (:dwarves "the dwarves")
                       (:orcs "the orcs") (:dead "the dead") (t "their people")))))
     (when (and (grog-get u :spells) (not old))
       (list (format nil "Casts ~{~(~A~)~^ or ~} within ~D squares at the start of each Dark Host turn. Power ~D of ~D (sheep 3, raise 2, bolt 1; one more each turn)."
                     (grog-get u :spells) *nightspire-spell-range* (nightspire-power e u) *nightspire-power-max*)))
     (when (member (%ns-people u) (%ns-fallen e))
       (list "Their hero has fallen: a column worse attacking.")))))

;;; ---- the computer player --------------------------------------------------------------------------------------

(defun nightspire-ai-score (ai u s sc)
  "Heroes stand with the strongest of their people who are in contact, and never alone next to the enemy; the
sorcerers keep within reach of the enemy but out of contact; sheep go to Lady Elowen."
  (let* ((e (grog-ai-engine ai)) (side (grog-ai-side ai))
         (adj (some (lambda (n) (gethash n (grog-ai-enemy-at ai))) (grog-neighbours s))))
    (cond ((nightspire-sheep-p e u)
           (let ((el (grog-unit e :elowen)))
             (if (and el (%ns-able-hero-p e el))
                 (- sc (* 4 (grog-distance s (grog-unit-square el))))
                 sc)))
          ((eq (grog-unit-id u) :malgrith)          ; the Witch-King keeps his tower
           (- sc (* 30 (grog-distance s (grog-parse "1806")))))
          ((grog-get u :spells)
           (let ((near (some (lambda (p) (<= (grog-distance s (cdr p)) *nightspire-spell-range*)) (grog-ai-enemies ai))))
             (+ sc (if near 6 0) (if adj -25 0) (if (grog-at e s side) 2 0))))
          ((%ns-hero-p u)
           (let ((friends (remove-if-not (lambda (x) (and (not (eq x u)) (> (grog-attack x) 0) (%ns-leads-p u x))) (grog-at e s side))))
             (cond ((and adj (null friends)) (- sc 25))
                   (friends (+ sc 4 (if adj 8 0) (* 0.3 (reduce #'+ (mapcar #'grog-attack friends)))))
                   (t sc))))
          (t sc))))

;;; ---- the battle -----------------------------------------------------------------------------------------------

(defun %ns-unit (id side kind a d m square long people &rest more)
  (append (list :id id :side side :type kind :size "" :a a :d d :m m :long long :people people
                :formation (case people (:men "Aldermere") (:elves "Silverwood") (:dwarves "Ironhold")
                             (:orcs "The horde") (:dead "The dead") (t "Nightspire")))
          (and square (list :sq square))
          more))

(define-grognard-scenario nightspire
  :title "Nightspire"
  :subtitle "The storming of the Witch-King's citadel"
  :style :pictures
  :intro '("For three hundred years Malgrith the Witch-King has ruled the Ash Wastes from Nightspire, a black citadel among dead mountains. Now his horde is over the Greywater and on the road to Aldermere."
           "The men of Aldermere under Prince Aldric, the elves of Silverwood under Lady Elowen and, a day behind, the dwarves of Ironhold under Brokk Stonehelm march the other way to end him: across the Greywater at Greyford, past the Barrows and the Black Tower, to the one way into Nightspire."
           "Against them come orcs and wolf riders under Uzgar, trolls, a wyvern, the walking dead of Morrowgast the lich, Vesska the hag, whose spells turn regiments into sheep, and in his tower the Witch-King himself.")
  :sides '((:id :al :name "Alliance" :adj "Alliance" :colour "#28588a" :ink "#f2e8c8" :posture :attack
            :about "Beat the horde in the field, cross the Greywater and take Nightspire. Keep the heroes with the regiments they lead, and Lady Elowen near the front to undo the hag's sheep.")
           (:id :dh :name "Dark Host" :adj "Dark Host" :colour "#2a1e2e" :ink "#b8d870" :posture :attack
            :about "Send Uzgar's horde west to meet the Alliance in the field and bleed it, turn its best regiments into sheep, and hold the Barrows, the Black Tower and Nightspire with the dead and the Black Guard. If the way is open, burn Aldermere."))
  :order '(:al :dh)
  :turns 12
  :stack 2
  :fog t
  :defensive-fire 2
  :step-vp 1
  :legend '((#\S . :silverwood) (#\I . :ironhills) (#\B . :barrows) (#\A . :ash) (#\M . :peaks) (#\b . :bridge)
            (#\d . :ford) (#\T . :tower) (#\N . :citadel))
  :terrain '((:silverwood :name "Silverwood" :colour "#2c5a3a" :ink "#9ccaa4" :pattern :pines :glyph "♠"
              :move (:foot 2 :track 4 :wheel nil) :shift -1 :open nil :los nil)
             (:ironhills :name "The Ironhills" :colour "#8a7a64" :ink "#4e4234" :pattern :rough :glyph "^"
              :move (:foot 2 :track 3 :wheel 4) :shift -1 :open nil :los t)
             (:barrows :name "The Barrows" :colour "#6e7462" :ink "#34382c" :pattern :hills :glyph "∩"
              :move (:foot 1 :track 2 :wheel 2) :shift -1 :open nil :los t)
             (:ash :name "Ash Wastes" :colour "#8c8680" :ink "#5e5852" :pattern :rough :glyph "·"
              :move (:foot 1 :track 1 :wheel 2) :shift 0 :open t :los t)
             (:peaks :name "Dead mountains" :colour "#47424a" :ink "#26222a" :pattern :hills :glyph "▲"
              :move nil :shift 0 :open nil :los nil :impassable t)
             (:bridge :name "Greyford bridge" :colour "#a49c86" :ink "#5a5040" :pattern :town :glyph "="
              :move (:foot 1 :track 1 :wheel 1) :shift -1 :open nil :los t)
             (:ford :name "The ford" :colour "#6a90a8" :ink "#3e6684" :pattern :marsh :glyph "≈"
              :move (:foot 3 :track 3 :wheel nil) :shift -1 :open nil :los t)
             (:tower :name "The Black Tower" :colour "#3a3438" :ink "#9a3030" :pattern :town :glyph "■"
              :move (:foot 1 :track 2 :wheel 1) :shift -2 :open nil :los nil :stand t)
             (:citadel :name "Nightspire" :colour "#221c26" :ink "#7a4a9a" :pattern :town :glyph "♜"
              :move (:foot 1 :track 2 :wheel 2) :shift -2 :open nil :los nil :stand t :stack 3))
  :map '("SSSS::..f~..hhhMMM"
         "SSSS:...f~...BB.AM"
         "tSSS:....d...BB.AA"
         ":SS::....~..f...AA"
         "::::.....~..ff.TAM"
         "C::......b.....AAN"
         "t::......~..mm.AAM"
         "::h......~.mmm..AM"
         ":hII.....m.mmm..MM"
         "hIII:....m..m...hM"
         "IIII:...f......hhM"
         "IIII::..f.....hhMM")
  :roads '((:road "0106" "1806") (:road "1506" "1605") (:trail "0112" "0409" "0506") (:trail "0103" "0503" "1003" "1404"))
  :labels '(("0106" . "Aldermere") ("0202" . "Silverwood") ("0311" . "The Ironhills") ("1006" . "Greyford")
            ("1003" . "The ford") ("1208" . "The Fenmire") ("1402" . "The Barrows") ("1703" . "Ash Wastes")
            ("1605" . "The Black Tower") ("1806" . "Nightspire") ("0112" . "Road from Ironhold"))
  :objectives '(("0106" :name "Aldermere" :vp 10 :owner :al :for :dh)
                ("1806" :name "Nightspire" :vp 10 :owner :dh :for :al)
                ("1605" :name "The Black Tower" :vp 4 :owner :dh :for :al)
                ("1006" :name "Greyford" :vp 3 :owner :dh))
  :supply '(:al (:from :w :range 20) :dh (:from :e :range 20))
  :unit-types '((:knights :name "Knights" :symbol :horse :move :track :armor t)
                (:footmen :name "Men-at-arms" :symbol :infantry :move :foot)
                (:bowmen :name "Archers" :symbol :artillery :picture :archer :move :foot :zoc nil :support t)
                (:riders :name "Riders" :symbol :horse :move :track :spot 3)
                (:axes :name "Dwarf axes" :symbol :infantry :move :foot)
                (:engine :name "Siege engine" :symbol :artillery :move :wheel :zoc nil :support t :fate "is smashed")
                (:hero :name "Hero" :symbol :hq :picture :hero :move :track :zoc nil :stack 0 :fate "is slain")
                (:sorcerer :name "Sorcerer" :symbol :hq :picture :wizard :move :foot :zoc nil :stack 0 :fate "is destroyed")
                (:orcs :name "Orc warband" :symbol :infantry :move :foot :fate "is cut to pieces")
                (:wolves :name "Wolf riders" :symbol :horse :move :track :spot 3 :fate "scatters")
                (:troll :name "Troll" :symbol :infantry :picture :troll :move :foot :fate "is hewn down")
                (:wyvern :name "Wyvern" :symbol :horse :picture :wyvern :move :fly :spot 4 :fate "falls from the sky")
                (:skeletons :name "Skeletons" :symbol :infantry :picture :undead :move :foot :supply nil :fate "falls apart")
                (:wights :name "Barrow-wights" :symbol :infantry :picture :undead :move :foot :supply nil :fate "goes back into the dark")
                (:dread :name "Dread riders" :symbol :horse :picture :undead :move :track :supply nil :fate "are unhorsed")
                (:guard :name "Black Guard" :symbol :infantry :move :foot :fate "dies to a man")
                (:sheep :name "Sheep" :symbol :infantry :picture :sheep :move :foot :zoc nil :support nil :fate "is eaten"))
  :units (list
          ;; the Alliance: the men of Aldermere before the city, the elves in Silverwood, the dwarves on the road
          (%ns-unit :aldric :al :hero 0 1 6 "0406" "Prince Aldric of Aldermere" :men :steps 1 :vp 4 :lead 1 :short "Aldric" :name "ALDRIC")
          (%ns-unit :knights1 :al :knights 6 4 6 "0406" "The Knights of the Rose" :men :name "ROSE" :size "II")
          (%ns-unit :knights2 :al :knights 6 4 6 "0407" "The Knights of the Lantern" :men :name "LANTRN" :size "II")
          (%ns-unit :maa1 :al :footmen 5 5 4 "0305" "Aldermere men-at-arms" :men :name "M-A-A" :size "III")
          (%ns-unit :maa2 :al :footmen 5 5 4 "0307" "The city guard of Aldermere" :men :name "GUARD" :size "III")
          (%ns-unit :longbow :al :bowmen 4 3 4 "0306" "The longbowmen of the Marches" :men :range 2 :name "LONGBW" :size "II")
          (%ns-unit :outriders :al :riders 3 2 7 "0504" "Outriders" :men :steps 1 :name "OUTRDR" :size "I")
          (%ns-unit :elowen :al :hero 0 1 6 "0303" "Lady Elowen of Silverwood" :elves :steps 1 :vp 4 :lead 1 :spot 3 :short "Elowen" :name "ELOWEN")
          (%ns-unit :wardens :al :footmen 5 5 5 "0303" "The wardens of Silverwood" :elves :name "WARDNS" :size "III")
          (%ns-unit :elfbows :al :bowmen 5 3 5 "0203" "The elven archers" :elves :range 3 :name "ELF BW" :size "II")
          (%ns-unit :elfriders :al :riders 4 3 7 "0404" "Silverwood riders" :elves :name "ELF RD" :size "II")
          (%ns-unit :brokk :al :hero 0 2 4 nil "Brokk Stonehelm of Ironhold" :dwarves :steps 1 :vp 4 :lead 1
                    :arrive 2 :at "0112" :short "Brokk" :name "BROKK")
          (%ns-unit :axes1 :al :axes 5 6 3 nil "The axes of Ironhold" :dwarves :arrive 2 :at "0112" :name "AXES" :size "III")
          (%ns-unit :axes2 :al :axes 5 6 3 nil "The king's hearthguard" :dwarves :arrive 2 :at "0211" :name "HEARTH" :size "III")
          (%ns-unit :xbows :al :bowmen 4 4 3 nil "Dwarf crossbows" :dwarves :range 2 :arrive 2 :at "0211" :name "XBOWS" :size "II")
          (%ns-unit :engine :al :engine 6 2 3 nil "The great siege engine Doomhammer" :dwarves :steps 1 :range 2 :vp 2
                    :arrive 3 :at "0108" :name "ENGINE")
          ;; the Dark Host: the horde over the river, the dead in the Barrows, the Witch-King in his citadel
          (%ns-unit :uzgar :dh :hero 0 2 5 "0806" "Uzgar the warlord" :orcs :steps 1 :vp 4 :lead 1 :short "Uzgar" :name "UZGAR")
          (%ns-unit :troll1 :dh :troll 7 5 3 "0806" "The hill troll Grumbac" :orcs :name "TROLL" :posture :attack)
          (%ns-unit :orcs1 :dh :orcs 4 3 4 "0805" "The Broken Fang" :orcs :name "FANG" :size "III" :posture :attack)
          (%ns-unit :orcs2 :dh :orcs 4 3 4 "0807" "The Red Hand" :orcs :name "R HAND" :size "III" :posture :attack)
          (%ns-unit :wolves1 :dh :wolves 4 2 7 "0703" "Wolf riders of the Ash" :orcs :name "WOLVES" :size "II" :posture :attack)
          (%ns-unit :wolves2 :dh :wolves 4 2 7 "0709" "Wolf riders of the Fen" :orcs :name "WOLVES" :size "II" :posture :attack)
          (%ns-unit :vesska :dh :sorcerer 0 1 4 "1106" "Vesska the hag" :orcs :steps 1 :vp 4 :lead 1
                    :spells '(:sheep :bolt) :sheep 4 :bolt 4 :short "Vesska" :name "VESSKA")
          (%ns-unit :orcs3 :dh :orcs 4 4 4 "1106" "The Bridge Guard" :orcs :name "BRIDGE" :size "III")
          (%ns-unit :dread :dh :dread 5 4 7 "1207" "The dread riders" :dead :name "DREAD" :size "II")
          (%ns-unit :wyvern :dh :wyvern 5 3 8 "1305" "The wyvern Skarath" :orcs :steps 1 :vp 2 :name "WYVERN")
          (%ns-unit :morrowgast :dh :sorcerer 0 2 4 "1402" "Morrowgast the lich" :dead :steps 1 :vp 4 :lead 1
                    :spells '(:raise :bolt) :bolt 4 :short "Morrowgast" :name "MORROW")
          (%ns-unit :skel1 :dh :skeletons 3 4 3 "1402" "A legion of skeletons" :dead :posture :defend :name "SKEL" :size "III")
          (%ns-unit :skel2 :dh :skeletons 3 4 3 "1403" "A legion of skeletons" :dead :posture :defend :name "SKEL" :size "III")
          (%ns-unit :wights :dh :wights 5 4 4 "1503" "The barrow-wights" :dead :posture :defend :name "WIGHTS" :size "II")
          (%ns-unit :troll2 :dh :troll 7 5 3 "1505" "The cave troll Oghrim" :orcs :posture :defend :name "TROLL")
          (%ns-unit :orcs4 :dh :orcs 4 4 4 "1605" "The tower garrison" :orcs :posture :defend :name "TOWER" :size "III")
          (%ns-unit :guard :dh :guard 6 6 3 "1806" "The Black Guard of Nightspire" :all :steps 3 :posture :defend :name "BLK GD" :size "III")
          (%ns-unit :malgrith :dh :sorcerer 0 3 4 "1806" "Malgrith the Witch-King" :all :steps 1 :vp 10 :lead 2
                    :spells '(:sheep :bolt) :sheep 3 :bolt 3 :short "The Witch-King" :name "MALGRT")
          ;; bones in the ground, for Morrowgast to raise
          (%ns-unit :risen1 :dh :skeletons 3 3 3 nil "Risen dead" :dead :steps 1 :risen t :arrive 999 :posture :defend :name "RISEN" :size "II")
          (%ns-unit :risen2 :dh :skeletons 3 3 3 nil "Risen dead" :dead :steps 1 :risen t :arrive 999 :posture :defend :name "RISEN" :size "II"))
  :help '("THE MARCH. Twelve turns: three days of dawn, day, dusk and night. The Alliance moves first, from Aldermere in the west; Nightspire is at the east edge, and can be attacked only from the three squares west of it. The Greywater can be crossed at Greyford bridge and the ford, or round its end in the Fenmire. Elves move through Silverwood, and dwarves through the Ironhills, as over open ground. At night only elves see beyond the next square, and the dead attack a column better. The wyvern flies over anything. The dwarves come up the Ironhold road on turn 2, their siege engine on turn 3."
          "HEROES. Aldric, Elowen and Brokk; Uzgar, Vesska, Morrowgast and the Witch-King. They don't attack alone and don't count for stacking. An attack made from a hero's square by their people gains a column (the Witch-King 2; only the best hero counts), and a square a hero stands in is a column harder to take. At the start of their side's turn each hero restores a step to one worn unit of their people within 2 squares that isn't next to the enemy. If a hero falls, their people attack a column worse for the rest of the battle, and with the Witch-King gone the whole Host does. Brokk and the siege engine are each a column against walls (the Black Tower and Nightspire)."
          "SPELLS. At the start of each Dark Host turn the sorcerers gather a point of power (up to 3) and cast, by themselves, at an enemy they can see within 3 squares. Sheep takes 3 power: Vesska (on 4 or more) and the Witch-King (on 3) turn the most dangerous enemy into a sheep, keeping up to 2 each. A bolt takes 1 and a step on the same roll; heroes are proof against bolts. Morrowgast raises a band of skeletons beside him (2) when there are bones to raise, else throws bolts on 4. Lady Elowen within 2 squares makes Sheep one harder, and a sheep next to her at the start of the Alliance turn is itself again; a sorcerer's sheep are freed when the sorcerer dies. A sheep can't fight, and killing it is worth 2 to the Dark Host (a hero 4)."
          "WINNING. Holding Nightspire at the end of a turn wins the Alliance the war at once; holding Aldermere wins it for the Dark Host. Otherwise each side scores every enemy step destroyed, heroes 4, the Witch-King 10, the siege engine and the wyvern 2; the Alliance scores the Black Tower (4) and both score Greyford (3) for whoever holds it. The Alliance has come to end the Witch-King, not to trade blows: it must finish 12 ahead to win, 22 for a clear victory; the Dark Host wins clearly if the Alliance finishes less than 2 ahead.")
  :hooks (list :on-turn #'nightspire-on-turn :on-end-turn #'nightspire-on-end-turn :on-eliminate #'nightspire-on-eliminate
               :combat-shifts #'nightspire-combat-shifts :can-support #'nightspire-can-support
               :enter-cost #'nightspire-enter-cost :spot #'nightspire-spot :unit-notes #'nightspire-unit-notes
               :victory #'nightspire-victory :turn-name #'nightspire-turn-name :ai-score #'nightspire-ai-score))
