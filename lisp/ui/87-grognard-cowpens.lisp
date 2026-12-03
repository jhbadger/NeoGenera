;;;; 87-grognard-cowpens.lisp -- Cowpens: South Carolina, 17 January 1781.  The first Grognard scenario.
;;;;
;;;; Daniel Morgan has a thousand men, half of them militia, in a cattle pasture with a river at his back.  Banastre
;;;; Tarleton has marched all night to catch him and attacks at sunrise.  Morgan has told the militia exactly what to
;;;; do: fire two volleys, then fall back behind the Continentals on the rise.
;;;;
;;;; A model for new scenarios: everything a battle needs is in one DEFINE-GROGNARD-SCENARIO form, and the rules of
;;;; its own (the volleys, the night march, the trap) are hook functions.

(in-package :cl)

(defparameter *cowpens-volleys* 2 "What a skirmisher fires before falling back.")
(defparameter *cowpens-rally* 2 "How near Morgan a skirmisher must be to load again.")
(defparameter *cowpens-worn* 5 "From 7:40 the night march tells on the British.")
(defparameter *cowpens-turn-about* 6 "7:50: the Continentals face about and fire.")
(defparameter *cowpens-threshold* 4 "The British must finish this far ahead.")

(defun %cowpens-volleys (e)
  (or (gg-flag e :volleys) (setf (gg-flag e :volleys) (make-hash-table))))

(defun cowpens-volleys-left (e u)
  "Volleys a skirmisher has left now: what it had at the start of the American turn, less any fired since."
  (let ((n (gethash (gg-unit-id u) (%cowpens-volleys e) *cowpens-volleys*)))
    (max 0 (- n (if (gg-unit-fired u) 1 0) (if (and (eq (gg-side e) :br) (gg-unit-dfired u)) 1 0)))))

(defun cowpens-can-support (e u)
  "Riflemen and militia fire only while they have volleys left."
  (or (not (gg-get u :volleys)) (> (cowpens-volleys-left e u) 0)))

(defun cowpens-unit-notes (e u)
  (and (gg-get u :volleys) (list (format nil "Volleys left: ~D of ~D." (cowpens-volleys-left e u) *cowpens-volleys*))))

(defun cowpens-on-turn (e side)
  "At the start of the American turn each skirmisher pays for what it fired, and those that have fallen back near
Morgan, out of reach of the British, load again."
  (if (eq side :am)
      (let ((v (%cowpens-volleys e)) (morgan (gg-unit e :morgan)) (foes (mapcar #'gg-unit-square (gg-alive e :br))) (rallied 0))
        (dolist (u (gg-alive e :am))
          (when (gg-get u :volleys)
            (let ((n (- (gethash (gg-unit-id u) v *cowpens-volleys*) (if (gg-unit-fired u) 1 0) (if (gg-unit-dfired u) 1 0))))
              (when (and (gg-alive-p morgan) (<= (gg-distance (gg-unit-square u) (gg-unit-square morgan)) *cowpens-rally*)
                         (every (lambda (f) (> (gg-distance (gg-unit-square u) f) 1)) foes))
                (when (< n *cowpens-volleys*) (incf rallied))
                (setq n *cowpens-volleys*))
              (setf (gethash (gg-unit-id u) v) (max 0 n)))))
        (cond ((= (gg-engine-turn e) 1) (gg-say e "\"Two volleys, boys, at the men with the epaulettes!\""))
              ((> rallied 0) (gg-say e "Morgan rides among the militia: ~D compan~:@P load and form again." rallied))))
      (cond ((= (gg-engine-turn e) 1) (gg-say e "Tarleton forms his line across the road and the drums beat the advance."))
            ((= (gg-engine-turn e) *cowpens-worn*)
             (gg-say e "The British have marched since three in the morning. They are worn out.")))))

(defun cowpens-on-eliminate (e u where)
  (declare (ignore where))
  (case (gg-unit-id u)
    (:tarleton (gg-say e "Tarleton is down! The Legion scatters."))
    (:morgan (setf (gg-flag e :morgan-down) t) (gg-say e "Morgan has fallen! The militia lose heart."))
    (t (when (eq (gg-unit-kind u) :gun) (gg-say e "A grasshopper is taken, its gunners dead around it.")))))

(defun cowpens-combat-shifts (e target attackers guns)
  "From turn 5 the British attack a column worse (the night march); an American attack from three squares or more
gains a column (surrounded); with Morgan dead the Americans attack a column worse."
  (declare (ignore target guns))
  (let ((out nil))
    (if (eq (gg-side e) :br)
        (when (and attackers (>= (gg-engine-turn e) *cowpens-worn*)) (push (cons -1 "worn out") out))
        (progn
          (when (>= (length (remove-duplicates (mapcar #'gg-unit-square attackers))) 3) (push (cons 1 "surrounded") out))
          (when (gg-flag e :morgan-down) (push (cons -1 "Morgan is down") out))))
    out))

(defun cowpens-victory (e)
  (let* ((m (- (gg-vp e :br) (gg-vp e :am))) (th *cowpens-threshold*)
         (score (format nil "British ~D VP, Americans ~D." (gg-vp e :br) (gg-vp e :am))))
    (cond ((>= m (+ th 8)) (values :br (format nil "British victory. ~A Morgan's army is destroyed and the back country is quiet." score)))
          ((>= m th) (values :br (format nil "British marginal victory. ~A Morgan gets away over the Broad River with what he can save." score)))
          ((> m (- th 8)) (values :am (format nil "American marginal victory. ~A Tarleton draws off, and Morgan marches north with his prisoners." score)))
          (t (values :am (format nil "American victory. ~A Tarleton's army is caught between the Continentals and the horse and taken almost to a man." score))))))

(defun cowpens-turn-name (turn)
  "Ten minutes a turn, from seven in the morning."
  (let ((m (+ (* 7 60) (* (- turn 1) 10)))) (values "17 Jan 1781" (format nil "~D:~2,'0D" (floor m 60) (mod m 60)))))

(defun cowpens-ai-score (ai u s sc)
  "Morgan's plan: a skirmisher with no volleys left goes back to Morgan to load, the Continentals keep the rise,
the horse waits behind the second rise until the British are worn out; the British go straight at the rise."
  (let* ((e (gg-ai-engine ai)) (morgan (gg-unit e :morgan)))
    (if (eq (gg-ai-side ai) :am)
        (cond ((and (gg-get u :volleys) (gg-alive-p morgan) (= 0 (cowpens-volleys-left e u)))
               (- sc (* 4 (max 0 (- (gg-distance s (gg-unit-square morgan)) 1)))))
              ((and (eq (gg-unit-kind u) :line) (< (gg-engine-turn e) *cowpens-turn-about*))
               (- sc (* 3 (gg-distance s (gg-parse (getf (gg-unit-spec u) :sq))))))
              ((and (eq (gg-unit-kind u) :dragoons) (< (gg-engine-turn e) *cowpens-worn*))
               (- sc (* 4 (gg-distance s (gg-parse "0702")))))
              ((eq (gg-unit-id u) :morgan) (- sc (* 6 (gg-distance s (gg-parse "0705")))))
              (t sc))
        (if (member (gg-unit-kind u) '(:gun :hq))
            sc
            (+ (- sc (* 1.2 (gg-distance s (gg-parse "0706"))))
               (if (some (lambda (n) (gg-at e n :am)) (gg-neighbours s)) 7 0))))))

(defun %cowpens-unit (id side kind a d m square long colour formation &rest more)
  (append (list :id id :side side :type kind :size "II" :a a :d d :m m :sq square :long long :colour colour
                :formation formation)
          more))

(define-grognard-scenario cowpens
  :title "Cowpens"
  :subtitle "South Carolina, 17 January 1781"
  :intro '("January 1781. Cornwallis has sent Banastre Tarleton, the most feared officer in the South, to destroy Daniel Morgan's little army before it can raise the back country against him. Tarleton has his British Legion, light infantry, the 7th and the 71st, two small guns, and a name for giving no quarter."
           "Morgan has stopped at the Cowpens, an open pasture where drovers rest their cattle, with the Broad River six miles behind him and no way out. He means to fight there. All night he walks among the militia's fires: two volleys, boys, at the men with the epaulettes, and then fall back. Old Morgan will be there."
           "Tarleton's men have marched since three in the morning. At sunrise they come out of the trees on the Green River road and see the riflemen in front, the militia behind them, and on the rise the Continentals of Maryland and Delaware. Tarleton forms his line at once and attacks.")
  :sides '((:id :br :name "British" :adj "British" :colour "#b02a24" :ink "#f4ecd8" :posture :attack
            :about "Drive the militia off and break the Continentals on the rise before the Americans can get away. Don't spend the 71st too soon.")
           (:id :am :name "Americans" :adj "American" :colour "#2e4a86" :ink "#f0e0b0" :posture :defend
            :about "Let the riflemen and the militia fire their volleys and fall back to rally near Morgan; hold the rise with the Continentals; and keep Washington's horse out of sight until the British are worn out."))
  :order '(:am :br)
  :turns 8
  :stack 2
  :fog t
  :defensive-fire 2
  :step-vp 1
  :legend '((#\p . :park) (#\m . :ravine))
  :terrain '((:clear :name "Pasture" :colour "#b4b47a" :ink "#94945a")
             (:fields :name "Winter grass" :colour "#c0b880" :ink "#9c9460")
             (:park :name "Scattered trees" :colour "#98a466" :ink "#5e7240" :pattern :park :glyph "♣" :shift 0
              :open t :los nil :move (:foot 1 :track 1 :wheel 2))
             (:hills :name "The rise" :colour "#c4b27a" :ink "#9a8656" :shift 0 :move (:foot 1 :track 1 :wheel 2))
             (:ravine :name "Wet ravine" :colour "#7e9470" :ink "#4a7a8a" :pattern :marsh :glyph "≈" :shift -1
              :open nil :los t :move (:foot 2 :track nil :wheel nil))
             (:woods :name "Woods" :colour "#5a7038" :ink "#36501e")
             (:forest :name "Pine woods" :colour "#3e5a2c" :ink "#203a16"))
  :map '("Ff.p..:..p.fF"
         "f.p..hhh..p.f"
         "m..p.hhh.p..m"
         "m.p.......p.m"
         "m..hhhhhhh..m"
         "mp.hhhhhhh.pm"
         "m.p.......p.m"
         "mp..p...p..pm"
         "m...p.p.p...m"
         "m.p.......p.m"
         "mp..p.p.p..pm"
         "m..p.....p..m"
         ".p..p...p..p."
         "p..:...:...p.")
  :roads '((:road "1114" "0705" "0301"))
  :labels '(("0705" . "The rise") ("0602" . "Second rise") ("0301" . "to Broad River") ("1114" . "Green River road")
            ("0109" . "Ravine") ("1309" . "Ravine"))
  :objectives '(("0706" :name "The rise" :vp 6 :owner :am :for :br)
                ("0705" :name "Morgan's post" :vp 3 :owner :am :for :br))
  :supply '(:br (:from :s :range 14) :am (:from :n :range 14))
  :unit-types '((:line :name "Line infantry" :symbol :infantry :move :foot)
                (:light :name "Light infantry" :symbol :infantry :move :foot :spot 3)
                (:rifles :name "Riflemen" :symbol :infantry :move :foot :support t :volleys t :zoc nil :fate "is ridden down")
                (:militia :name "Militia" :symbol :infantry :move :foot :support t :volleys t :fate "scatters")
                (:dragoons :name "Dragoons" :symbol :horse :move :track :armor t :spot 3)
                (:gun :name "Grasshopper" :symbol :artillery :move :wheel :zoc nil :support t :fate "is taken")
                (:hq :name "Commander" :symbol :hq :move :track :zoc nil :stack 0))
  :units (list
          ;; Morgan's army: the riflemen in front, Pickens's militia behind them, the Continentals on the rise, and
          ;; the horse in reserve
          (%cowpens-unit :rif1 :am :rifles 3 2 4 "0511" "McDowell's North Carolina riflemen" "#5e6a3a" "Skirmishers"
                         :steps 1 :range 2 :name "MCDWL" :size "I")
          (%cowpens-unit :rif2 :am :rifles 3 2 4 "0911" "Cunningham's Georgia riflemen" "#5e6a3a" "Skirmishers"
                         :steps 1 :range 2 :name "CNNGHM" :size "I")
          (%cowpens-unit :mil1 :am :militia 2 2 3 "0409" "South Carolina militia" "#7a6a4a" "Pickens's militia"
                         :range 1 :name "SC MIL")
          (%cowpens-unit :mil2 :am :militia 2 2 3 "0709" "Pickens's own men" "#7a6a4a" "Pickens's militia"
                         :range 1 :name "PICKNS")
          (%cowpens-unit :mil3 :am :militia 2 2 3 "1009" "North Carolina and Georgia militia" "#7a6a4a"
                         "Pickens's militia" :range 1 :name "NC MIL")
          (%cowpens-unit :va1 :am :line 4 4 3 "0506" "Virginia militia, old Continentals: Triplett's" "#4a5e8a"
                         "Howard's line" :name "TRPLT")
          (%cowpens-unit :md :am :line 5 4 3 "0706" "The Maryland Continentals under Howard" "#2e4a86" "Howard's line"
                         :steps 3 :name "MD" :vp 2 :posture (list :attack *cowpens-turn-about*))
          (%cowpens-unit :de :am :line 5 4 3 "0806" "The Delaware Continentals under Kirkwood" "#2e4a86"
                         "Howard's line" :name "DE" :posture (list :attack *cowpens-turn-about*))
          (%cowpens-unit :va2 :am :line 4 4 3 "1006" "Virginia militia, old Continentals: Tate's" "#4a5e8a"
                         "Howard's line" :name "TATE")
          (%cowpens-unit :wash :am :dragoons 5 3 6 "0702" "William Washington's Continental dragoons" "#e0d8c0"
                         "Washington's horse" :name "WASHTN" :posture (list :attack *cowpens-worn*))
          (%cowpens-unit :mccall :am :dragoons 4 2 6 "0602" "McCall's mounted militia" "#e0d8c0" "Washington's horse"
                         :name "MCCALL" :posture (list :attack *cowpens-worn*))
          (%cowpens-unit :morgan :am :hq 0 1 5 "0705" "Daniel Morgan" "#2e4a86" "Morgan" :steps 1 :vp 4 :size ""
                         :name "MORGAN")
          ;; Tarleton's army
          (%cowpens-unit :drag1 :br :dragoons 5 3 6 "0313" "British Legion dragoons" "#2a5a3a" "The Legion" :name "LEG DR")
          (%cowpens-unit :drag2 :br :dragoons 5 3 6 "1113" "British Legion dragoons" "#2a5a3a" "The Legion" :name "LEG DR")
          (%cowpens-unit :lgd17 :br :dragoons 4 3 6 "0714" "17th Light Dragoons" "#b02a24" "The Legion" :name "17 LD"
                         :size "I")
          (%cowpens-unit :light :br :light 4 3 4 "0413" "Light infantry companies" "#b02a24" "The line" :name "LIGHT")
          (%cowpens-unit :legion :br :line 4 3 3 "0613" "British Legion infantry" "#2a5a3a" "The line" :name "LEG INF")
          (%cowpens-unit :fus7 :br :line 4 3 3 "0913" "7th Foot, the Fusiliers" "#b02a24" "The line" :steps 3 :name "7TH")
          (%cowpens-unit :gun1 :br :gun 3 1 3 "0713" "A three-pounder" "#3a3a5a" "The guns" :steps 1 :range 2 :vp 2
                         :name "GUN 1" :size "")
          (%cowpens-unit :gun2 :br :gun 3 1 3 "0813" "A three-pounder" "#3a3a5a" "The guns" :steps 1 :range 2 :vp 2
                         :name "GUN 2" :size "")
          (%cowpens-unit :hl71 :br :line 5 4 3 "0814" "1st Battalion, 71st Highlanders (Fraser's)" "#a43a2e"
                         "The reserve" :steps 3 :name "71ST" :release 3)
          (%cowpens-unit :tarleton :br :dragoons 3 2 6 "0714" "Banastre Tarleton" "#2a5a3a" "Tarleton" :steps 1 :vp 4
                         :size "" :name "TARLTN"))
  :help '("THE FIELD. The Americans move first. A cattle pasture with scattered trees, wet ravines on both flanks (no horses), and two low rises: the Continentals on the first, and Washington's horse out of sight behind the second. Units are seen within 2 squares, 1 among the trees. Eight turns of ten minutes from seven in the morning."
          "VOLLEYS. Riflemen (range 2) and militia (range 1) don't attack: like guns they fire into attacks and into the British attacks on anyone near them, and can't be hurt firing. Each has 2 volleys. At the start of the American turn, one within 2 squares of Morgan and not next to a British unit loads again. Up to 2 fire into each British attack."
          "THE TRAP. From 7:40 the British have been marching for nearly five hours, and attack a column worse. An American attack made from 3 squares or more gains a column: surrounded. The 71st is held in reserve until turn 3. If Morgan falls, American attacks lose a column."
          "WINNING. The British score the rise (6) and Morgan's post (3) if they hold them at the end, every American step destroyed, and Morgan 4 more. The Americans score every British step, Tarleton 4 more and each gun 2. The British must finish 4 ahead to win, 12 ahead for a clear victory; the Americans win clearly if they finish 4 or more ahead.")
  :hooks (list :on-turn #'cowpens-on-turn :on-eliminate #'cowpens-on-eliminate :combat-shifts #'cowpens-combat-shifts
               :can-support #'cowpens-can-support :unit-notes #'cowpens-unit-notes :victory #'cowpens-victory :turn-name #'cowpens-turn-name
               :ai-score #'cowpens-ai-score))
