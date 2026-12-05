;;;; 87-grognard-pickett.lisp -- Pickett's Charge: Gettysburg, 3 July 1863.  After the Python Grognard's scenario,
;;;; on squares.
;;;;
;;;; Lee's last throw at Gettysburg: three Confederate divisions against the centre of the Union line on Cemetery
;;;; Ridge, across nearly a mile of open fields, aiming for a copse of trees behind a low stone wall.  First the guns,
;;;; then the infantry.
;;;;
;;;; The hex game's wall and fences ran along hex sides.  Here the stone wall is an :EDGES wall along the sides of the
;;;; squares behind it, and an attack made entirely across it costs a column (COMBAT-SHIFTS); the fences along the
;;;; Emmitsburg Road cost a point to cross the road (ENTER-COST).

(in-package :grognard)

(defparameter *pickett-release* 3 "The infantry wait in the woods until this turn, while the guns fire.")
(defparameter *pickett-threshold* 2 "The Confederates must finish this far ahead (set from games between computer players).")

(defparameter *pickett-road* (grog-line (grog-parse "0514") (grog-parse "1101")) "The Emmitsburg Road's squares.")


(defun pickett-turn-name (turn)
  "Fifteen minutes a turn, from two in the afternoon."
  (let ((m (+ (* 14 60) (* (- turn 1) 15))))
    (values "3 Jul 1863" (format nil "~D:~2,'0D PM" (+ 1 (mod (- (floor m 60) 1) 12)) (mod m 60)))))

(defun %pickett-east-p (s)
  "Whether square S lies east of the Emmitsburg Road (the road's own squares are on neither side)."
  (and (not (member s *pickett-road*))
       ;; the side of the line from 0514 to 1101
       (< (- (* (- (grog-col s) 5) -13) (* (- (grog-row s) 14) 6)) 0)))

(defun pickett-enter-cost (e u a b cost)
  "The post-and-rail fences along the Emmitsburg Road: a point more to cross it, either way, except along the road."
  (declare (ignore u))
  (if (and (not (grog-road e a b)) (not (eq (%pickett-east-p a) (%pickett-east-p b)))
           (or (%pickett-east-p a) (%pickett-east-p b)))
      (+ cost 1)
      cost))

(defun pickett-combat-shifts (e target attackers guns)
  "The stone wall, if every attacker comes over it; canister from a battery in the square attacked; and a
bombardment's range: shell, not canister, beyond 3 squares, and beyond 6 much of it goes over the ridge."
  (let ((out nil))
    (when (and attackers (every (lambda (u) (grog-across-p e (grog-unit-square u) target :wall)) attackers))
      (push (cons -1 "the stone wall") out))
    (when (and attackers
               (some (lambda (u) (and (not (eq (grog-unit-side u) (grog-side e))) (grog-supports-p u))) (grog-at e target)))
      (push (cons -1 "canister") out))
    (when (and (null attackers) guns)
      (let ((d (reduce #'min (mapcar (lambda (u) (grog-distance (grog-unit-square u) target)) guns))))
        (cond ((> d 6) (push (cons -3 "long range") out))
              ((> d 3) (push (cons -1 "medium range") out)))))
    (nreverse out)))

(defun pickett-short-p (e u)
  "After the cannonade the Confederate batteries are short of ammunition (the reserve train had been moved away):
from the infantry's release each fires only every other turn."
  (and (eq (grog-unit-side u) :cs) (grog-supports-p u) (>= (grog-engine-turn e) *pickett-release*)
       (oddp (+ (grog-engine-turn e) (length (string (grog-unit-id u)))))))

(defun pickett-can-support (e u) (not (pickett-short-p e u)))

(defun pickett-unit-notes (e u)
  (cond ((and (eq (grog-unit-side u) :cs) (grog-supports-p u) (>= (grog-engine-turn e) *pickett-release*))
         (list (if (pickett-short-p e u) "Short of ammunition: silent this turn." "Short of ammunition: fires every other turn.")))))

(defun pickett-on-turn (e side)
  (let ((turn (grog-engine-turn e)))
    (cond ((and (eq side :cs) (= turn 1))
           (grog-say e "One o'clock: two signal guns, and a hundred and fifty Confederate cannon open on Cemetery Ridge."))
          ((and (eq side :us) (= turn 1))
           (grog-say e "Hunt orders the Union guns to answer slowly and save their ammunition for the infantry."))
          ((and (eq side :cs) (= turn *pickett-release*))
           (grog-say e "\"General, shall I advance?\" Longstreet can only nod. The lines step out of the woods."))
          ((and (eq side :cs) (= turn (+ 2 *pickett-release*)))
           (grog-say e "Wilcox and Lang go forward on the right, too late to help Pickett.")))))

(defun pickett-on-eliminate (e u where)
  (declare (ignore where))
  (case (grog-unit-id u)
    (:armistd (grog-say e "Armistead's men are gone; he fell among Cushing's guns, his hat on his sword point."))
    (:cushing (grog-say e "Cushing's battery is silent: the lieutenant fired his last canister and fell by his guns."))
    (:webb (grog-say e "The Philadelphia Brigade is broken at the Angle."))))

(defun pickett-victory (e)
  "The Confederates score the ground they hold and Union losses, the Union Confederate losses, and the margin
decides: the attackers must come out 2 ahead, 9 for a clear victory; 5 behind is a clear defeat."
  (let* ((cs (grog-vp e :cs)) (us (grog-vp e :us)) (m (- cs us))
         (score (format nil "Confederates ~D VP, Union ~D." cs us)))
    (cond ((>= m (+ *pickett-threshold* 7))
           (values :cs (format nil "Confederate victory. ~A The Union centre is broken." score)))
          ((>= m *pickett-threshold*) (values :cs (format nil "Confederate marginal victory. ~A" score)))
          ((> m -5) (values :us (format nil "Union marginal victory. ~A The ridge holds, at a price." score)))
          (t (values :us (format nil "Union victory. ~A The high water mark: the charge breaks against the wall, and Lee says \"It is all my fault.\"" score))))))

(defun %pickett-brigade (id side a d square long formation &rest more)
  "An infantry brigade: attack, defence, and the square it starts in (NIL if it arrives later, with :arrive and :at)."
  (append (list :id id :side side :type :infantry :size "X" :a a :d d :m 3 :steps (getf more :steps 3)
                :long long :formation formation)
          (and square (list :sq square))
          (and (eq side :cs) (not (getf more :release)) (list :release *pickett-release*))
          more))

(defun %pickett-guns (id side a range square long formation &rest more)
  "Artillery: attack, range and the square it starts in."
  (append (list :id id :side side :type :artillery :size "II" :a a :d 3 :m (getf more :m 2) :range range :steps 1
                :long long :formation formation)
          (and square (list :sq square))
          more))

(define-grognard-scenario pickett
  :title "Pickett's Charge"
  :subtitle "Gettysburg, 3 July 1863"
  :intro '("Gettysburg, Pennsylvania, the third day. Lee's attacks on both ends of the Union line have failed. He believes the centre, on Cemetery Ridge, must be weak, and that one great blow will break the Army of the Potomac."
           "Longstreet has the task, and doesn't believe in it. Three divisions will go in: Pickett's fresh Virginians on the right, and Pettigrew's and Trimble's men, battered on the first day, on the left. Their aiming point is a small copse of trees behind a low stone wall, near where the wall turns a right angle."
           "Before the infantry go, the Confederate guns along Seminary Ridge will try to silence the Union batteries. Then the lines must cross almost a mile of open fields, climb the fences along the Emmitsburg Road, and go up the slope into the guns and the wall.")
  :sides '((:id :cs :name "Confederates" :adj "Confederate" :colour "#b8b6aa" :ink "#1a1a1a" :posture :attack
            :about "Break the Union centre: take the Angle and the copse of trees, and hold them.")
           (:id :us :name "Union" :adj "Union" :colour "#3a5a9a" :ink "#f4f4f4" :posture :defend
            :about "Hold Cemetery Ridge. Let them come across the open ground into your guns."))
  :order '(:cs :us)
  :turns 10
  :stack 2
  :fog nil
  :defensive-fire 1
  :step-vp 1
  ;; rifled muskets and canister: an attacker pays for ground even when it wins, and only big odds drive a line
  ;; from its position
  :crt '(("1:2" "1:1" "1.5:1" "2:1" "3:1" "4:1" "5:1")
         ("A2" "A2" "A1" "A1" "A1" "EX" "EX")
         ("A2" "A1" "A1" "A1" "EX" "EX" "DR")
         ("A1" "A1" "EX" "EX" "EX" "DR" "D1R")
         ("A1" "EX" "EX" "DR" "D1R" "D1R" "D1R")
         ("EX" "DR" "DR" "D1R" "D1R" "D2R" "D2R")
         ("DR" "D1R" "D1R" "D2R" "D2R" "D2R" "DE"))
  :terrain '((:clear :name "Fields" :colour "#a9b86a" :ink "#8a9a50")
             (:fields :name "Wheat" :colour "#d2bf72" :ink "#b49e52")
             (:woods :colour "#4f7a3a" :ink "#2f5222")
             (:hills :name "Ridge" :colour "#b0b47a" :ink "#7a7c4a" :shift -1 :move (:foot 1 :track 2 :wheel 2))
             (:town :name "Farm" :colour "#b8a888" :ink "#8a3a2a" :shift -1))
  :map '("fh...........hhhhh"
         "hh.........:.f.hhh"
         "hh...t.......hh..."
         "ff...:.:..:..hhh.."
         "hf...::......hh..."
         "hf...........h.ht."
         "ff.:.:.......fh..."
         "ff...::t..::.h...."
         "ffff.........hh..."
         "fhff:....:...hhh.."
         "hfff....:..f.hhh.."
         "hff..........h...."
         "fff:......:..hh..."
         "fh...........hh...")
  :edges '((:wall "1402" :w) (:wall "1403" :w) (:wall "1404" :w) (:wall "1405" :w) (:wall "1306" :n :w)
           (:wall "1307" :w) (:wall "1308" :w) (:wall "1309" :w) (:wall "1310" :w))
  :roads '((:road "0514" "1101") (:road "1714" "1701") (:trail "0808" "1308") (:trail "0603" "1403"))
  :labels '(("0603" . "Bliss farm") ("0808" . "Codori farm") ("1306" . "The Angle") ("1407" . "Copse")
            ("1402" . "Ziegler's Grove") ("1706" . "Leister house") ("0102" . "Seminary Ridge")
            ("0310" . "Spangler's Woods") ("1513" . "Cemetery Ridge") ("1601" . "Cemetery Hill")
            ("0911" . "Emmitsburg Road"))
  :objectives '(("1407" :name "The copse" :vp 8 :owner :us :for :cs)
                ("1306" :name "The Angle" :vp 6 :owner :us :for :cs)
                ("1402" :name "Ziegler's Grove" :vp 2 :owner :us :for :cs)
                ("1310" :name "Harrow's line" :vp 2 :owner :us :for :cs))
  :units (list
          ;; the Army of Northern Virginia: Pickett on the right, Pettigrew and Trimble on the left, the guns in front
          (%pickett-brigade :kemper :cs 6 5 "0412" "Kemper's Brigade" "Pickett's Division" :name "KEMPER")
          (%pickett-brigade :garnett :cs 6 5 "0410" "Garnett's Brigade" "Pickett's Division" :name "GARNET")
          (%pickett-brigade :armistd :cs 7 5 "0311" "Armistead's Brigade" "Pickett's Division" :name "ARMIST")
          (%pickett-brigade :fry :cs 4 4 "0307" "Fry's (Archer's) Brigade" "Pettigrew's Division" :name "FRY")
          (%pickett-brigade :marshll :cs 5 4 "0306" "Marshall's (Pettigrew's) Brigade" "Pettigrew's Division" :name "MARSHL")
          (%pickett-brigade :davis :cs 4 4 "0305" "Davis's Brigade" "Pettigrew's Division" :name "DAVIS")
          (%pickett-brigade :mayo :cs 3 3 "0304" "Mayo's (Brockenbrough's) Brigade" "Pettigrew's Division" :steps 2 :name "MAYO")
          (%pickett-brigade :lane :cs 5 4 "0206" "Lane's Brigade" "Trimble's Division" :name "LANE")
          (%pickett-brigade :lowrnce :cs 4 4 "0207" "Lowrance's (Scales's) Brigade" "Trimble's Division" :name "LOWRNC")
          (%pickett-brigade :wilcox :cs 4 4 "0414" "Wilcox's Brigade" "Anderson's Division" :release (+ 2 *pickett-release*) :name "WILCOX")
          (%pickett-brigade :lang :cs 2 3 "0413" "Lang's (Perry's) Brigade" "Anderson's Division" :steps 2
                            :release (+ 2 *pickett-release*) :name "LANG")
          (%pickett-guns :alex1 :cs 5 10 "0511" "Alexander's and Cabell's battalions" "Alexander's artillery" :name "ALEX")
          (%pickett-guns :alex2 :cs 4 10 "0509" "Dearing's battalion" "Alexander's artillery" :name "DEARNG")
          (%pickett-guns :eshlmn :cs 4 10 "0613" "Eshleman's Washington Artillery" "Alexander's artillery" :name "ESHLMN")
          (%pickett-guns :henry :cs 3 10 "0408" "Henry's battalion" "Alexander's artillery" :name "HENRY")
          (%pickett-guns :hill1 :cs 4 10 "0303" "Poague's and Pegram's battalions" "Third Corps artillery" :name "PEGRAM")
          (%pickett-guns :hill2 :cs 3 10 "0302" "McIntosh's and Lane's battalions" "Third Corps artillery" :name "MCINTS")
          ;; the Army of the Potomac: the II Corps behind the wall, Stannard out in front, the guns along the ridge
          (%pickett-brigade :webb :us 4 6 "1306" "Webb's Philadelphia Brigade" "Gibbon's Division, II Corps" :name "WEBB")
          (%pickett-brigade :hall :us 4 6 "1308" "Hall's Brigade" "Gibbon's Division, II Corps" :name "HALL")
          (%pickett-brigade :harrow :us 5 6 "1310" "Harrow's Brigade" "Gibbon's Division, II Corps" :name "HARROW")
          (%pickett-brigade :smyth :us 4 6 "1404" "Smyth's Brigade" "Hays's Division, II Corps" :name "SMYTH")
          (%pickett-brigade :sherrll :us 4 4 "1503" "Sherrill's (Willard's) Brigade" "Hays's Division, II Corps" :name "SHERRL")
          (%pickett-brigade :stannrd :us 5 5 "1211" "Stannard's Vermont Brigade" "Doubleday's Division, I Corps" :name "STANRD")
          (%pickett-brigade :gates :us 3 4 "1411" "Gates's (Rowley's) Brigade" "Doubleday's Division, I Corps" :name "GATES")
          (%pickett-brigade :carroll :us 4 4 nil "Carroll's regiments" "Hays's Division, II Corps" :steps 2 :arrive 4 :at "1601"
                            :name "CARROL")
          (%pickett-brigade :vi :us 5 5 nil "Brigades from the VI Corps reserve" "VI Corps" :arrive 6 :at "1810" :name "VI")
          (%pickett-guns :cushing :us 5 10 "1307" "Cushing's Battery A, 4th US" "II Corps artillery" :name "CUSHNG")
          (%pickett-guns :arnold :us 5 10 "1405" "Arnold's and Woodruff's batteries" "II Corps artillery" :name "ARNOLD")
          (%pickett-guns :brown :us 5 10 "1409" "Brown's and Rorty's batteries" "II Corps artillery" :name "BROWN")
          (%pickett-guns :mcgilvy :us 10 10 "1412" "McGilvery's line of guns" "Artillery Reserve" :name "MCGILV")
          (%pickett-guns :rittnhs :us 3 14 "1614" "Rittenhouse's guns on Little Round Top" "V Corps artillery" :m 0 :name "RITTNH")
          (%pickett-guns :hazard :us 5 10 nil "Fresh batteries from the Artillery Reserve" "Artillery Reserve" :arrive 5 :at "1805"
                         :name "RESRV"))
  :help '("THE CANNONADE. Ten turns of fifteen minutes from two in the afternoon; the Confederates move first. For the first two turns the Confederate infantry wait in the woods while the guns on Seminary Ridge try to knock out the Union batteries. Artillery fires from its range without risk to itself, and the strongest battery in range of a square attacked adds its fire to the defence. Wilcox and Lang go in two turns after the rest, on the right."
          "THE ADVANCE. Brigades move 3 squares over open ground; the fences along the Emmitsburg Road cost a point more to cross. Only two brigades fit in a square, and each big brigade can lose three steps before it is gone. Union help comes: Carroll on turn 4 by Cemetery Hill, fresh guns on turn 5 and the VI Corps on turn 6 from the east."
          "THE WALL. An attack on a square behind the stone wall made only from the far side of it (the west, or the north into the Angle) costs a column. Attacking a square with a battery in it costs another (canister), and the ridge one more. Bombarding from more than 3 squares costs a column, from more than 6 three. After the cannonade the Confederate batteries are short of ammunition and each fires only every other turn."
          "WINNING. The Confederates score the copse of trees (8), the Angle (6), Ziegler's Grove and Harrow's line (2 each) if they hold them at the end, and every Union step destroyed; the Union scores every Confederate step. The Confederates must finish 2 ahead to win (9 for a clear victory); the Union wins clearly if it is 5 or more ahead.")
  :hooks (list :on-turn #'pickett-on-turn :on-eliminate #'pickett-on-eliminate :combat-shifts #'pickett-combat-shifts :can-support #'pickett-can-support
               :enter-cost #'pickett-enter-cost :unit-notes #'pickett-unit-notes :victory #'pickett-victory
               :turn-name #'pickett-turn-name))
