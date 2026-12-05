;;;; 87-grognard-window.lisp -- the Grognard window, in the :Games menu.
;;;;
;;;; The window first offers the scenarios and the sides: play either side against the computer, two players at one
;;;; screen, or watch the computer play itself.  In kitty and Ghostty the map is a picture (terrain, roads and counters
;;;; with NATO symbols); elsewhere it is drawn in coloured text, each square four cells by two (three by one when
;;;; space is short).  Beside the map: the turn, the score, the objectives, the unit or square under the mouse, the
;;;; odds of the attack being planned, the log and the buttons.
;;;;
;;;; Movement: click one of your units, then a marked square.  Combat: click an enemy unit next to yours; every unit
;;;; that can join in is chosen; click your units to leave them out or put them back, then click the target again (or
;;;; [Attack]).  E (or [End phase]) ends the phase.  The keyboard: arrows move the cursor, Enter clicks, Tab finds the
;;;; next unit with something to do, Escape cancels.

(in-package :grognard)

(defclass grognard (game-window)
  ((engine :initform nil :accessor gw-engine)
   (scenario :initform nil :accessor gw-scenario)        ; the scenario chosen on the opening page
   (humans :initform nil :accessor gw-humans)            ; the sides people play
   (ais :initform nil :accessor gw-ais)
   (state :initform :choose :accessor gw-state)          ; :choose :play :help
   (selected :initform nil :accessor gw-selected)        ; a unit
   (reach :initform nil :accessor gw-reach)              ; where it can go
   (target :initform nil :accessor gw-target)            ; the square to be attacked
   (attackers :initform nil :accessor gw-attackers)
   (guns :initform nil :accessor gw-support)
   (advance :initform nil :accessor gw-advance)          ; a fight won: may advance
   (last :initform nil :accessor gw-last)                ; the last move or fight, for the picture
   (waiting :initform nil :accessor gw-waiting)          ; what the computer just did, shown until a click or key
   (cursor :initform nil :accessor gw-cursor)
   (show-cursor :initform nil :accessor gw-show-cursor)
   (hover :initform nil :accessor gw-hover)              ; the square under the mouse
   (inspect :initform nil :accessor gw-inspect)          ; (square . n): the Nth unit there, clicked to be looked at
   (view :initform (list 0 0) :accessor gw-view)         ; the first column and row of the map shown
   (origin :initform nil :accessor gw-origin)            ; (x0 y0 sw sh vx vy ncols nrows): where the map is, in cells
   (followed :initform nil :accessor gw-followed)        ; (focus ncols nrows) the view last moved to show
   (press :initform nil :accessor gw-press)              ; (lx ly vx vy dragged): a press on the map, until released
   (speed :initform 160 :accessor gw-speed)              ; milliseconds between computer actions not waited on
   (help-page :initform 0 :accessor gw-help-page)
   (style :initform nil :accessor gw-style)
   ;; the log: how many lines it is scrolled back from the newest, and its size when last drawn
   (log-back :initform 0 :accessor gw-log-back)
   (log-lines :initform 0 :accessor gw-log-lines)
   (log-room :initform 1 :accessor gw-log-room)
   (log-width :initform 30 :accessor gw-log-width)))          ; :nato or :pictures; NIL for the scenario's own

(defmethod initialize-instance :after ((w grognard) &rest args)
  (declare (ignore args))
  (setf (gw-scenario w) (car *grog-scenarios*)))

(defparameter *gw-panel-width* 34 "Columns for the panel beside the map.")

(defun %gw-map-size (w)
  (let ((sc (gw-scenario w)))
    (if sc
        (values (reduce #'max (mapcar #'length (grog-scenario-map sc))) (length (grog-scenario-map sc)))
        (values 12 12))))

(defmethod game-size ((w grognard))
  (multiple-value-bind (c r) (%gw-map-size w)
    (values (+ (* 4 c) 4 *gw-panel-width*) (max 26 (+ (* 2 r) 3)))))

(defmethod game-pixel-budget ((w grognard)) 480000)

;;; ---- starting and playing -------------------------------------------------------------------------------------

(defun gw-start (w humans)
  "Begin a game of the chosen scenario, people playing the sides HUMANS (a list)."
  (let ((e (grog-new-engine (gw-scenario w))))
    (setf (gw-engine w) e (gw-humans w) humans
          (gw-ais w) (mapcar (lambda (s) (grog-make-ai e s)) (remove-if (lambda (s) (member s humans)) (grog-side-ids e)))
          (gw-state w) :play (gw-last w) nil (gw-waiting w) nil (gw-log-back w) 0 (gw-log-lines w) 0 (gw-cursor w) nil (gw-view w) (list 0 0)
          (gw-followed w) nil (gw-origin w) nil (gw-press w) nil)
    (gw-clear w)
    (gw-after-change w)
    (game-changed w)))

(defun gw-clear (w)
  (setf (gw-inspect w) nil (gw-selected w) nil (gw-reach w) nil (gw-target w) nil (gw-attackers w) nil (gw-support w) nil))

(defun gw-human-turn-p (w)
  (let ((e (gw-engine w))) (and e (not (grog-engine-over e)) (member (grog-side e) (gw-humans w)) t)))

(defun gw-viewer (w)
  "Whose eyes the map is seen through: the person playing (in a two-player game, the side moving); everything
when the computer plays both sides or the game is over."
  (let ((e (gw-engine w)) (h (gw-humans w)))
    (cond ((or (null e) (grog-engine-over e) (null h)) nil)
          ((null (cdr h)) (car h))
          ((member (grog-side e) h) (grog-side e))
          (t (car h)))))

(defun gw-shown-units (w square)
  "The units at SQ the viewer can see."
  (let ((e (gw-engine w)) (v (gw-viewer w)))
    (remove-if-not (lambda (u) (grog-sees-p e v u)) (grog-at e square))))

(defun gw-after-change (w)
  "After a phase ends: the computer's last move stops being shown once a person is playing.  (A person's combat
phase with nothing to attack waits for them to end it: the panel says so.)"
  (when (gw-human-turn-p w) (setf (gw-last w) nil)))

(defun gw-nothing-to-attack-p (w)
  (let ((e (gw-engine w)))
    (and (gw-human-turn-p w) (eq (grog-engine-phase e) :combat) (null (grog-targets e)) (null (gw-advance w)))))

(defun gw-end-phase (w)
  (when (and (gw-human-turn-p w) (null (gw-advance w)))
    (gw-clear w)
    (grog-end-phase (gw-engine w))
    (gw-after-change w)
    (game-changed w)))

(defun gw-select (w u)
  (setf (gw-selected w) u
        (gw-reach w) (and u (grog-moving-p (gw-engine w)) (grog-reachable (gw-engine w) u)))
  (game-changed w))

(defun gw-set-target (w square)
  (let ((e (gw-engine w)))
    (setf (gw-target w) square (gw-selected w) nil (gw-reach w) nil
          (gw-attackers w) (and square (grog-attackers-for e square)) (gw-support w) (and square (grog-supporters-for e square)))
    (game-changed w)))

(defun gw-attack (w)
  "Fight it out at the target with the chosen units."
  (let ((e (gw-engine w)) (square (gw-target w)))
    (when (and square (or (gw-attackers w) (gw-support w)))
      (let ((f (grog-resolve e square (gw-attackers w) (gw-support w))))
        (setf (gw-last w) (list :fight square))
        (gw-clear w)
        (when (and (grog-fight-vacated f) (grog-fight-advance f)) (setf (gw-advance w) f))
        (gw-after-change w)
        (game-changed w)))))

(defun gw-do-advance (w go)
  "After a fight that cleared the square: advance into it (up to the stacking limit) or stay."
  (let ((f (gw-advance w)) (e (gw-engine w)))
    (when f
      (when go
        (let ((cands (sort (copy-list (remove-if-not #'grog-alive-p (grog-fight-advance f))) #'> :key #'grog-defense)))
          (grog-advance e (subseq cands 0 (min (length cands) (grog-stack-at e (grog-fight-target f)))) (grog-fight-target f))))
      (setf (gw-advance w) nil)
      (gw-after-change w)
      (game-changed w))))

(defun gw-look-at (w square)
  "Show the units at SQUARE in the panel, the way a touch screen (with no mouse to hover) or the keyboard can: a
first click shows the top one, each click again the next in the stack."
  (let ((n (length (gw-shown-units w square))) (cur (gw-inspect w)))
    (setf (gw-inspect w) (cond ((= n 0) nil)
                               ((and cur (eql (car cur) square)) (cons square (mod (+ 1 (cdr cur)) n)))
                               (t (cons square 0))))
    (game-changed w)))

(defun gw-inspected (w)
  "The unit clicked to be looked at, and (values unit index count)."
  (let ((i (gw-inspect w)))
    (when i
      (let ((shown (gw-shown-units w (car i))))
        (when shown
          (let ((k (mod (cdr i) (length shown)))) (values (nth k shown) k (length shown))))))))

(defun gw-click-square (w square &optional (button 0))
  "A click on map square SQ: a move, a choice of unit or of attack, or else a look at what is there."
  (let ((e (gw-engine w)))
    (setf (gw-cursor w) square)
    (cond ((or (not (gw-human-turn-p w)) (gw-advance w)) (gw-look-at w square))
          ((/= button 0) (gw-clear w) (game-changed w))
          ((grog-moving-p e)
           (let* ((side (grog-side e)) (mine (grog-at e square side)) (sel (gw-selected w)))
             (cond ((and sel (gw-reach w) (gethash square (gw-reach w)))
                    (let ((path (grog-move e sel square)))
                      (setf (gw-last w) (list :move path))
                      (gw-select w (and (> (grog-unit-mp sel) 0) sel))))
                   (mine
                    ;; a second click on a stack picks the next unit in it
                    (let ((next (if (and sel (member sel mine)) (or (cadr (member sel mine)) (car mine)) (car mine))))
                      (setf (gw-inspect w) nil)
                      (gw-select w next)))
                   (t (gw-select w nil) (gw-look-at w square)))))
          (t
           (let ((tg (gw-target w)))
             (cond ((and tg (eql square tg)) (gw-attack w))
                   ((and tg (find square (append (grog-attackers-for e tg) (grog-supporters-for e tg)) :key #'grog-unit-square))
                    ;; take the units there out of the attack, or put them back
                    (let* ((all-a (remove-if-not (lambda (u) (eql (grog-unit-square u) square)) (grog-attackers-for e tg)))
                           (all-s (remove-if-not (lambda (u) (eql (grog-unit-square u) square)) (grog-supporters-for e tg)))
                           (in (or (intersection all-a (gw-attackers w)) (intersection all-s (gw-support w)))))
                      (if in
                          (setf (gw-attackers w) (set-difference (gw-attackers w) all-a)
                                (gw-support w) (set-difference (gw-support w) all-s))
                          (setf (gw-attackers w) (append (gw-attackers w) all-a) (gw-support w) (append (gw-support w) all-s)))
                      (game-changed w)))
                   ((member square (grog-targets e)) (setf (gw-inspect w) nil) (gw-set-target w square))
                   (t (gw-set-target w nil) (gw-look-at w square))))))))

(defun gw-next-unit (w)
  "Put the cursor on the next unit that can still move (or attack)."
  (let* ((e (gw-engine w))
         (ready (if (grog-moving-p e)
                    (remove-if-not (lambda (u) (> (grog-unit-mp u) 0)) (grog-alive e (grog-side e)))
                    (remove-if-not (lambda (u) (grog-attackers-for e u)) (grog-targets e))))
         (keys (if (grog-moving-p e) (mapcar #'grog-unit-square ready) ready))
         (cur (gw-cursor w)) (next (or (cadr (member cur keys)) (car keys))))
    (when next
      (setf (gw-cursor w) next (gw-show-cursor w) t)
      (when (grog-moving-p e) (gw-select w (find next ready :key #'grog-unit-square)))
      (game-changed w))))

(defun gw-computer-step (w)
  "The computer side whose turn it is does one thing.  A move or attack the viewer can see waits, described in the
panel, for a click or key (GW-WAITING), so it can be followed."
  (let* ((e (gw-engine w)) (ai (find (grog-side e) (gw-ais w) :key #'grog-ai-side)))
    (when ai
      (let* ((v (gw-viewer w)) (before (length (grog-engine-log e)))
             (seen (grog-visible e v))      ; who could be seen before: a table kept as it was, or :ALL
             (a (grog-ai-act ai))
             (news (reverse (subseq (grog-engine-log e) 0 (max 0 (- (length (grog-engine-log e)) before))))))
        (case (car a)
          (:move (let* ((u (second a)) (path (%gw-last-path e u)))
                   ;; a move out of the viewer's sight both ways is neither shown nor waited on
                   (if (or (eq seen :all) (gethash u seen) (grog-sees-p e v u))
                       (setf (gw-last w) (list :move path)
                             (gw-waiting w) (cons (format nil "~A moves to ~A." (grog-unit-long u) (grog-place e (third a))) news))
                       (setf (gw-last w) nil))))
          (:attack (setf (gw-last w) (list :fight (second a))
                         (gw-waiting w) (cons (format nil "~A attack ~A." (grog-side-name e (grog-side e)) (grog-place e (second a)))
                                              news))))
        (gw-after-change w)))))

(defun gw-continue (w)
  "Go on after a computer move shown and waited on."
  (when (gw-waiting w)
    (setf (gw-waiting w) nil)
    (game-changed w)
    t))

(defun %gw-last-path (e u)
  "The path of U's last move, from the events."
  (third (find-if (lambda (ev) (and (eq (car ev) :move) (eq (second ev) (grog-unit-id u)))) (grog-engine-events e))))

(defun gw-log-text (w width)
  "The log as lines WIDTH wide, oldest first."
  (loop for msg in (reverse (grog-engine-log (gw-engine w))) append (%gw-wrap msg width)))

(defun gw-scroll-log (w n)
  "Scroll the log N lines back (toward older events; negative toward newer)."
  ;; counted afresh: events may have come since the log was last drawn
  (setf (gw-log-lines w) (if (gw-engine w) (length (gw-log-text w (gw-log-width w))) 0))
  (setf (gw-log-back w) (max 0 (+ (min (gw-log-back w) (max 0 (- (gw-log-lines w) (gw-log-room w)))) n))))

(defmethod window-scroll-by ((w grognard) n)
  ;; the mouse wheel scrolls the log
  (when (eq (gw-state w) :play) (gw-scroll-log w (* 3 n)))
  t)

(defun gw-current-style (w)
  "How counters are drawn now: :NATO or :PICTURES (the player's choice, else the scenario's :style)."
  (or (gw-style w) (let ((sc (or (and (gw-engine w) (grog-engine-scenario (gw-engine w))) (gw-scenario w))))
                     (and sc (grog-scenario-style sc)))
      :nato))

(defmethod game-interval ((w grognard))
  (let ((e (gw-engine w)))
    (and (eq (gw-state w) :play) e (not (grog-engine-over e)) (not (gw-human-turn-p w)) (null (gw-waiting w)) (gw-speed w))))

(defmethod game-tick ((w grognard))
  (when (and (gw-engine w) (not (gw-human-turn-p w)) (null (gw-waiting w))) (gw-computer-step w) t))

;;; ---- the view: the part of the map shown, when it is too big for the window -------------------------------------

(defparameter *gw-min-square-rows* 2
  "In graphics, the fewest rows of cells a square is drawn on: a map that would need smaller squares scrolls.")

(defun gw-map-clipped-p (w)
  "Whether only part of the map is shown."
  (let ((o (gw-origin w)) (e (gw-engine w)))
    (and o e (or (< (nth 6 o) (grog-engine-cols e)) (< (nth 7 o) (grog-engine-rows e))))))

(defun %gw-focus (w)
  "The square the view should show: the cursor, the chosen unit, the target, or what the computer just did."
  (or (and (gw-show-cursor w) (gw-cursor w))
      (and (gw-selected w) (grog-unit-square (gw-selected w)))
      (gw-target w)
      (and (gw-waiting w)
           (let ((l (gw-last w)))
             (case (car l) (:move (car (last (second l)))) (:fight (second l)))))))

(defun %gw-set-view (w vx vy ncols nrows)
  "Show NCOLS x NROWS squares from column VX + 1 and row VY + 1, kept on the map; returns (values vx vy)."
  (let ((e (gw-engine w)))
    (setq vx (max 0 (min vx (- (grog-engine-cols e) ncols))) vy (max 0 (min vy (- (grog-engine-rows e) nrows))))
    (unless (equal (gw-view w) (list vx vy))
      (setf (gw-view w) (list vx vy))
      (game-changed w))
    (values vx vy)))

(defun %gw-fit-view (w ncols nrows)
  "Settle the view of NCOLS x NROWS squares, moving it to what is in question when that changes (and only then,
so the player can scroll away from it)."
  (let ((vx (first (gw-view w))) (vy (second (gw-view w))) (focus (%gw-focus w)))
    (unless (equal (gw-followed w) (list focus ncols nrows))
      (setf (gw-followed w) (list focus ncols nrows))
      (when focus
        (setq vx (max (min vx (- (grog-col focus) 1)) (- (grog-col focus) ncols))
              vy (max (min vy (- (grog-row focus) 1)) (- (grog-row focus) nrows)))))
    (%gw-set-view w vx vy ncols nrows)))

(defun gw-scroll-map (w dc dr)
  "Scroll the map DC and DR half views (right and down when positive)."
  (let ((o (gw-origin w)))
    (when (and o (gw-engine w))
      (destructuring-bind (x0 y0 sw sh vx vy ncols nrows) o
        (declare (ignore x0 y0 sw sh))
        (%gw-set-view w (+ vx (* dc (max 1 (floor ncols 2)))) (+ vy (* dr (max 1 (floor nrows 2)))) ncols nrows)))
    t))

(defun %gw-in-map-p (w lx ly)
  (let ((o (gw-origin w)))
    (and o (destructuring-bind (x0 y0 sw sh vx vy ncols nrows) o
             (declare (ignore vx vy))
             (and (<= x0 lx) (< lx (+ x0 (* sw ncols))) (<= y0 ly) (< ly (+ y0 (* sh nrows))))))))

(defmethod window-mouse ((w grognard) kind lx ly button mods)
  ;; on the map a press acts when it is let go, unless the map was dragged in between: dragging scrolls it
  (let ((p (gw-press w)))
    (cond ((and (eq kind :press) (= button 0) (eq (gw-state w) :play) (gw-engine w) (%gw-in-map-p w lx ly))
           (setf (gw-press w) (list lx ly (first (gw-view w)) (second (gw-view w)) nil))
           t)
          ((and p (eq kind :drag))
           (destructuring-bind (x0 y0 sw sh vx vy ncols nrows) (gw-origin w)
             (declare (ignore x0 y0 vx vy))
             (let ((dc (round (- lx (first p)) sw)) (dr (round (- ly (second p)) sh)))
               (when (or (/= dc 0) (/= dr 0) (fifth p))
                 (setf (car (nthcdr 4 p)) t)
                 (%gw-set-view w (- (third p) dc) (- (fourth p) dr) ncols nrows))))
           t)
          ((and p (eq kind :release))
           (setf (gw-press w) nil)
           (unless (fifth p) (call-next-method w :press (first p) (second p) button mods))
           t)
          (t (call-next-method)))))

;;; ---- input ----------------------------------------------------------------------------------------------------

(defun %gw-move-cursor (w dc dr)
  (let ((e (gw-engine w)))
    (multiple-value-bind (cols rows) (%gw-map-size w)
      (let ((c (if (gw-cursor w) (grog-col (gw-cursor w)) (floor (+ cols 1) 2)))
            (r (if (gw-cursor w) (grog-row (gw-cursor w)) (floor (+ rows 1) 2))))
        (declare (ignore e))
        (setf (gw-cursor w) (grog-sq (max 1 (min cols (+ c dc))) (max 1 (min rows (+ r dr)))) (gw-show-cursor w) t
              (gw-inspect w) nil)
        (game-changed w)
        t))))

(defmethod game-key ((w grognard) key)
  (let ((c (key-code key)) (ch (cl::%key-char key)))
    (case (gw-state w)
      (:choose
       (cond ((and ch (char<= #\1 ch #\4)) (game-action w (nth (- (char-code ch) 49) '(:play-first :play-second :two :watch))) t)
             ((and ch (char= ch #\h)) (game-action w :help) t)
             (t nil)))
      (:help (cond ((eq c :escape) (game-action w :back) t)
                   ((or (eq c :down) (eql ch #\Space)) (incf (gw-help-page w)) t)
                   ((eq c :up) (setf (gw-help-page w) (max 0 (- (gw-help-page w) 1))) t)
                   ((eql ch #\h) (game-action w :back) t)
                   (t nil)))
      (t
       (cond ((and (member c '(:up :down :left :right)) (/= 0 (logand (key-mods key) +shift+)))
              (gw-scroll-map w (case c (:left -1) (:right 1) (t 0)) (case c (:up -1) (:down 1) (t 0))))
             ((gw-waiting w)
              ;; the computer's move is on show: the log, help, pictures and a new game work as ever; anything else goes on
              (cond ((eql ch #\h) (game-action w :help) t)
                    ((eql ch #\p) (game-action w :style) t)
                    ((eq c :pgup) (game-action w :log-older) t)
                    ((eq c :pgdn) (game-action w :log-newer) t)
                    ((eq c :end) (setf (gw-log-back w) 0) t)
                    ((eql ch #\n) (game-action w :new) t)
                    ((eql ch #\q) nil)
                    (t (gw-continue w) t)))
             ((gw-advance w)
              (cond ((eq c :return) (gw-do-advance w t) t)
                    ((eq c :escape) (gw-do-advance w nil) t)
                    (t nil)))
             ((eq c :up) (%gw-move-cursor w 0 -1))
             ((eq c :down) (%gw-move-cursor w 0 1))
             ((eq c :left) (%gw-move-cursor w -1 0))
             ((eq c :right) (%gw-move-cursor w 1 0))
             ((or (eq c :return) (eql ch #\Space))
              (setf (gw-show-cursor w) t)
              (when (gw-cursor w) (gw-click-square w (gw-cursor w)))
              t)
             ((or (eq c :tab) (eql c 9)) (when (gw-human-turn-p w) (gw-next-unit w)) t)
             ((eq c :escape) (gw-clear w) (game-changed w) t)
             ((eql ch #\e) (gw-end-phase w) t)
             ((eql ch #\a) (gw-attack w) t)
             ((eql ch #\h) (game-action w :help) t)
             ((eql ch #\p) (game-action w :style) t)
             ((eq c :pgup) (game-action w :log-older) t)
             ((eq c :pgdn) (game-action w :log-newer) t)
             ((eq c :end) (setf (gw-log-back w) 0) t)
             ((eql ch #\n) (game-action w :new) t)
             (t nil))))))

(defmethod game-action ((w grognard) action)
  (let ((sides (and (gw-scenario w) (mapcar (lambda (s) (getf s :id)) (grog-scenario-sides (gw-scenario w))))))
    (case action
      (:play-first (gw-start w (list (first sides))))
      (:play-second (gw-start w (list (second sides))))
      (:two (gw-start w sides))
      (:watch (gw-start w nil))
      (:new (setf (gw-state w) :choose (gw-engine w) nil) (gw-clear w) (setf (gw-advance w) nil) (game-changed w))
      (:help (setf (gw-state w) (if (eq (gw-state w) :help) (if (gw-engine w) :play :choose) :help) (gw-help-page w) 0)
             (game-changed w))
      (:back (setf (gw-state w) (if (gw-engine w) :play :choose)) (game-changed w))
      (:end-phase (gw-end-phase w))
      (:attack (gw-attack w))
      (:cancel (gw-clear w) (game-changed w))
      (:advance (gw-do-advance w t))
      (:stay (gw-do-advance w nil))
      (:log-older (gw-scroll-log w (max 1 (- (gw-log-room w) 1))))
      (:log-newer (gw-scroll-log w (- (max 1 (- (gw-log-room w) 1)))))
      (:style (setf (gw-style w) (if (eq (gw-current-style w) :pictures) :nato :pictures)) (game-changed w))
      (:continue (gw-continue w))
      (:map-left (gw-scroll-map w -1 0))
      (:map-right (gw-scroll-map w 1 0))
      (:map-up (gw-scroll-map w 0 -1))
      (:map-down (gw-scroll-map w 0 1))
      (t (when (and (consp action) (eq (car action) :scenario))
           (setf (gw-scenario w) (cdr action) (gw-style w) nil)   ; each battle opens in its own style
           (game-fit-window w)
           (game-changed w))))))

(defun %gw-square-at-pixel (w px py)
  (let ((img (game-view-image w :map)) (e (gw-engine w)) (o (gw-origin w)))
    (when (and img e o)
      (let ((c (+ 1 (nth 4 o) (floor (* px (nth 6 o)) (image-width img))))
            (r (+ 1 (nth 5 o) (floor (* py (nth 7 o)) (image-height img)))))
        (grog-sq (max 1 (min (grog-engine-cols e) c)) (max 1 (min (grog-engine-rows e) r)))))))

(defun %gw-square-at-cell (w lx ly)
  (let ((o (gw-origin w)))
    (when o
      (destructuring-bind (x0 y0 sw sh vx vy ncols nrows) o
        (let ((dx (- lx x0)) (dy (- ly y0)))
          (when (and (>= dx 0) (>= dy 0) (< (floor dx sw) ncols) (< (floor dy sh) nrows))
            (let ((square (grog-sq (+ 1 vx (floor dx sw)) (+ 1 vy (floor dy sh)))))
              (and (grog-on-map-p (gw-engine w) square) square))))))))

(defmethod game-click ((w grognard) id px py kind button)
  (when (and (eq id :map) (eq kind :press) (eq (gw-state w) :play))
    (let ((square (%gw-square-at-pixel w px py)))
      (cond ((gw-waiting w) (gw-continue w))
            (square (setf (gw-show-cursor w) nil) (gw-click-square w square button)))))
  t)

(defmethod game-cell-click ((w grognard) lx ly kind button)
  (when (and (eq kind :press) (eq (gw-state w) :play) (gw-engine w))
    (let ((square (%gw-square-at-cell w lx ly)))
      (cond ((gw-waiting w) (gw-continue w) t)
            (square (setf (gw-show-cursor w) nil) (gw-click-square w square button))))))

(defun gw-square-doc (w square)
  "What the mouse line says about square SQ."
  (let* ((e (gw-engine w)) (tr (grog-terrain e square)) (o (grog-objective e square))
         (units (gw-shown-units w square))
         (text (format nil "~A~@[ ~A~]: ~A~@[ (~A)~]~@[; ~A~]~{, ~A~}" (grog-square-name square)
                       (let ((p (grog-place e square))) (and (string/= p (grog-square-name square)) p))
                       (getf tr :name)
                       (let ((eds (grog-edges e square)))
                         (and eds (format nil "~{~A~^, ~}"
                                          (mapcar (lambda (ed) (format nil "~(~A~) on the ~A" (getf (cdr (assoc (car ed) *grog-edge-types*)) :name)
                                                                       (ecase (cdr ed) (:n "north") (:s "south") (:e "east") (:w "west"))))
                                                  eds))))
                       (and o (format nil "~A ~D VP" (grog-side-name e (grog-control e square)) (getf o :vp)))
                       (mapcar (lambda (u) (format nil "~A ~A" (grog-unit-name u) (grog-values u))) units))))
    (cond ((not (gw-human-turn-p w)) text)
          ((and (gw-reach w) (gethash square (gw-reach w))) (format nil "L: move here   ~A" text))
          ((and (gw-target w) (eql square (gw-target w))) (format nil "L: attack   ~A" text))
          ((and (not (grog-moving-p e)) (member square (grog-targets e))) (format nil "L: plan an attack here   ~A" text))
          ((and (grog-moving-p e) (grog-at e square (grog-side e))) (format nil "L: choose this unit   ~A" text))
          (t text))))

(defmethod game-hover ((w grognard) id px py)
  (when (and (eq id :map) (eq (gw-state w) :play))
    (let ((square (%gw-square-at-pixel w px py)))
      (unless (eql square (gw-hover w))
        (setf (gw-hover w) square)
        (when (and (gw-inspect w) (not (eql square (car (gw-inspect w))))) (setf (gw-inspect w) nil)))
      (and square (gw-square-doc w square)))))

(defmethod game-cell-hover ((w grognard) lx ly)
  (when (and (eq (gw-state w) :play) (gw-engine w))
    (let ((square (%gw-square-at-cell w lx ly)))
      (unless (eql square (gw-hover w))
        (setf (gw-hover w) square)
        (when (and (gw-inspect w) (not (eql square (car (gw-inspect w))))) (setf (gw-inspect w) nil)))
      (and square (gw-square-doc w square)))))

(defmethod game-help ((w grognard))
  (case (gw-state w)
    (:choose "1-4 choose a game   H help   Q quit")
    (:help "Up/Down page   H or Escape back")
    (t (cond ((gw-waiting w) "Click or press any key to continue   PgUp/PgDn log  P pictures  H help  N new")
             ((gw-nothing-to-attack-p w) "Nothing to attack: E or [End phase] ends your turn   PgUp/PgDn log  H help  N new")
             ((and (gw-engine w) (grog-moving-p (gw-engine w)))
              "Click a unit, then a square; any other to look at it   Arrows Enter Tab  E end phase  P pictures  PgUp/PgDn log  H help")
             (t "Click a target, your units to leave out, the target to attack; any other square to look at it   E end phase  H help  N new")))))

;;; ---- the layout -----------------------------------------------------------------------------------------------

(defmethod game-layout ((w grognard) iw ih)
  (if (and (eq *graphics* :kitty) (eq (gw-state w) :play) (gw-engine w))
      (multiple-value-bind (c r) (%gw-map-size w)
        ;; squares as big as fit, but no smaller than *GW-MIN-SQUARE-ROWS*: then part of the map is shown
        (let* ((asp (cl::%cell-aspect)) (mw (max 8 (- iw *gw-panel-width* 2)))
               (s (max (min (/ ih r) (/ mw (* c asp))) (min *gw-min-square-rows* ih (/ mw asp))))
               (ncols (max 1 (min c (floor mw (* s asp))))) (nrows (max 1 (min r (floor ih s))))
               (rows (max 4 (floor (* s nrows)))) (cols (max 4 (floor (* s ncols asp)))))
          (multiple-value-bind (vx vy) (%gw-fit-view w ncols nrows)
            (setf (gw-origin w) (list 0 0 (/ cols ncols) (/ rows nrows) vx vy ncols nrows)))
          (list (list :map 0 0 cols rows))))
      nil))

;;; ---- the picture (kitty and Ghostty) --------------------------------------------------------------------------

;;; a 3x5 font for the numbers on the counters: each glyph is fifteen bits, rows top to bottom
(defparameter *gw-font*
  (let ((h (make-hash-table)))
    (loop for (ch bits) on '(#\0 "111101101101111" #\1 "010110010010111" #\2 "111001111100111" #\3 "111001111001111"
                             #\4 "101101111001001" #\5 "111100111001111" #\6 "111100111101111" #\7 "111001010010010"
                             #\8 "111101111101111" #\9 "111101111001111" #\- "000000111000000" #\( "010100100100010"
                             #\) "010001001001010" #\  "000000000000000")
          by #'cddr
          do (setf (gethash ch h) bits))
    h))

(defun gw-draw-text (img x y text k color)
  "Draw TEXT (digits, -, parentheses) at X, Y with pixels K wide."
  (loop for ch across text for i from 0
        do (let ((bits (gethash ch *gw-font*)))
             (when bits
               (dotimes (j 15)
                 (when (char= (char bits j) #\1)
                   (image-fill-rect img (+ x (* i 4 k) (* (mod j 3) k)) (+ y (* (floor j 3) k)) k k color)))))))

(defun %gw-rand (square n) (mod (* (+ (* square 7919) (* n 104729)) 2654435761) 1000))

(defun gw-draw-terrain (img e square x y sw sh)
  (let* ((tr (grog-terrain e square)) (bg (grog-colour (getf tr :colour))) (ink (grog-colour (getf tr :ink)))
         (m (min sw sh)))
    (image-fill-rect img x y sw sh bg)
    (flet ((rx (n) (+ x (floor (* sw (%gw-rand square n)) 1000))) (ry (n) (+ y (floor (* sh (%gw-rand square (+ n 50))) 1000))))
      (case (getf tr :pattern)
        (:grass (dotimes (i 4) (image-fill-rect img (rx i) (ry i) (max 1 (floor m 24)) (max 1 (floor m 12)) ink)))
        (:fields (loop for i from 1 to 3 do (image-fill-rect img x (+ y (floor (* i sh) 4)) sw (max 1 (floor m 24)) ink)))
        ((:trees :park)
         (dotimes (i (if (eq (getf tr :pattern) :park) 3 6))
           (let ((cx (+ x (floor sw 8) (floor (* (- sw (floor sw 4)) (%gw-rand square i)) 1000)))
                 (cy (+ y (floor sh 8) (floor (* (- sh (floor sh 4)) (%gw-rand square (+ i 50))) 1000))))
             (image-disc img cx cy (* m 0.12) ink))))
        (:pines
         (dotimes (i 5)
           (let ((cx (+ x (floor sw 8) (floor (* (- sw (floor sw 4)) (%gw-rand square i)) 1000)))
                 (cy (+ y (floor sh 6) (floor (* (- sh (floor sh 3)) (%gw-rand square (+ i 50))) 1000))) (r (* m 0.12)))
             (image-fill-polygon img (list (cons cx (- cy r)) (cons (+ cx r) (+ cy r)) (cons (- cx r) (+ cy r))) ink))))
        ((:hills :rough)
         (dotimes (i 2)
           (let ((cx (rx i)) (cy (ry i)) (r (* m 0.14)) (th (max 1 (floor m 20))))
             (image-line img (- cx r) (+ cy (* 0.6 r)) cx (- cy (* 0.6 r)) ink th)
             (image-line img cx (- cy (* 0.6 r)) (+ cx r) (+ cy (* 0.6 r)) ink th))))
        (:marsh (dotimes (i 4) (image-fill-rect img (rx i) (ry i) (floor m 5) (max 1 (floor m 20)) ink)))
        (:town (dotimes (i 4) (image-fill-rect img (+ x (floor (* sw (+ 1 (* 2 (mod i 2)))) 5)) (+ y (floor (* sh (+ 1 (* 2 (floor i 2)))) 5))
                                               (floor sw 5) (floor sh 5) ink)))
        (:water (dotimes (i 3) (image-fill-rect img (rx i) (+ y (floor (* sh (+ 1 i)) 4)) (floor m 3) (max 1 (floor m 16)) ink)))))))

;;; Pictures, for the :pictures style: a soldier, a horse and rider, a cannon... drawn in the box X, Y, BW x BH,
;;; facing right, in INK with LIGHT for the lighter parts.  A unit type picks one with :picture (by default the
;;; picture of the same name as its :symbol).

(defun %gw-ellipse (cx cy rx ry)
  (loop for i below 16 collect (let ((a (/ (* i 2 pi) 16))) (cons (+ cx (* rx (cos a))) (+ cy (* ry (sin a)))))))

(defun gw-draw-picture (img pic x y bw bh ink light)
  "Draw picture PIC in the box X, Y, BW x BH; NIL if there is no such picture."
  (flet ((px (u) (+ x (* u bw))) (py (v) (+ y (* v bh))) (th (f) (max 1 (round (* f bh)))))
    (flet ((pt (u v) (cons (px u) (py v)))
           (ln (u0 v0 u1 v1 f &optional (c ink)) (image-line img (px u0) (py v0) (px u1) (py v1) c (th f)))
           (disc (u v r &optional (c ink)) (image-disc img (px u) (py v) (max 1.0 (* r bh)) c)))
      (flet ((poly (c &rest uv) (image-fill-polygon img (loop for (u v) on uv by #'cddr collect (pt u v)) c))
             (soldier (u)                       ; a soldier at U across the box, his musket on his shoulder
               (disc u 0.13 0.11)
               (image-fill-rect img (round (px (- u 0.05))) (round (py -0.04)) (max 1 (round (* 0.1 bw))) (max 1 (round (* 0.1 bh))) ink)
               (image-fill-polygon img (list (pt (- u 0.07) 0.27) (pt (+ u 0.07) 0.27) (pt (+ u 0.08) 0.64) (pt (- u 0.08) 0.64)) ink)
               (ln (- u 0.04) 0.62 (- u 0.07) 1.0 0.1)
               (ln (+ u 0.04) 0.62 (+ u 0.07) 1.0 0.1)
               (ln (- u 0.06) 0.32 (- u 0.1) 0.6 0.08)
               (ln (+ u 0.06) 0.32 (+ u 0.11) 0.52 0.08)
               (ln (+ u 0.15) -0.02 (+ u 0.1) 0.8 0.06)))
        (case pic
          (:infantry (if (< bh 24) (soldier 0.45) (progn (soldier 0.3) (soldier 0.66))) t)
          (:horse
           (image-fill-polygon img (mapcar (lambda (p) (pt (car p) (cdr p))) (%gw-ellipse 0.45 0.58 0.25 0.14)) ink)
           (poly ink 0.62 0.52 0.72 0.26 0.8 0.28 0.74 0.62)
           (poly ink 0.72 0.24 0.92 0.36 0.9 0.44 0.74 0.38)
           (ln 0.27 0.64 0.23 1.0 0.08) (ln 0.36 0.66 0.38 1.0 0.08) (ln 0.56 0.66 0.54 1.0 0.08) (ln 0.65 0.64 0.69 1.0 0.08)
           (ln 0.21 0.52 0.12 0.82 0.08)
           (poly ink 0.38 0.46 0.5 0.46 0.48 0.14 0.4 0.14)
           (disc 0.44 0.06 0.09)
           (ln 0.5 0.2 0.66 -0.02 0.06 light)
           t)
          (:artillery
           (ln 0.22 0.62 0.86 0.3 0.16)
           (disc 0.86 0.3 0.09)
           (ln 0.42 0.62 0.08 0.94 0.1)
           (disc 0.46 0.66 0.34)
           (disc 0.46 0.66 0.24 light)
           (dotimes (i 4) (let ((a (/ (* i pi) 4))) (ln (- 0.46 (* 0.15 (cos a))) (- 0.66 (* 0.24 (sin a))) (+ 0.46 (* 0.15 (cos a))) (+ 0.66 (* 0.24 (sin a))) 0.05)))
           (disc 0.46 0.66 0.08)
           t)
          (:armor
           (poly ink 0.08 0.68 0.92 0.68 0.84 0.98 0.16 0.98)
           (dotimes (i 5) (disc (+ 0.22 (* i 0.14)) 0.83 0.07 light))
           (poly ink 0.14 0.44 0.86 0.44 0.9 0.68 0.1 0.68)
           (poly ink 0.34 0.44 0.64 0.44 0.6 0.22 0.38 0.22)
           (ln 0.6 0.32 0.98 0.3 0.1)
           t)
          (:mech
           (poly ink 0.06 0.4 0.78 0.4 0.94 0.62 0.94 0.78 0.06 0.78)
           (poly ink 0.06 0.74 0.56 0.74 0.5 0.98 0.12 0.98)
           (dotimes (i 3) (disc (+ 0.18 (* i 0.13)) 0.86 0.07 light))
           (disc 0.8 0.84 0.15) (disc 0.8 0.84 0.06 light)
           t)
          (:recon
           (poly ink 0.08 0.42 0.8 0.42 0.94 0.6 0.94 0.76 0.06 0.76)
           (poly ink 0.38 0.42 0.62 0.42 0.58 0.24 0.42 0.24)
           (ln 0.58 0.32 0.86 0.3 0.07)
           (disc 0.24 0.82 0.17) (disc 0.24 0.82 0.07 light)
           (disc 0.74 0.82 0.17) (disc 0.74 0.82 0.07 light)
           t)
          (:antitank
           (ln 0.24 0.62 0.98 0.5 0.1)
           (poly ink 0.36 0.3 0.5 0.3 0.5 0.7 0.36 0.7)
           (ln 0.4 0.66 0.08 0.96 0.08) (ln 0.4 0.66 0.3 0.98 0.08)
           (disc 0.5 0.78 0.2) (disc 0.5 0.78 0.08 light)
           t)
          (:engineer                         ; a pick and a shovel, crossed
           (ln 0.2 0.96 0.78 0.1 0.08)
           (poly ink 0.68 0.02 0.9 0.14 0.84 0.3 0.62 0.2)
           (ln 0.8 0.96 0.24 0.12 0.08)
           (ln 0.08 0.24 0.42 0.0 0.09)
           t)
          (:hq
           (ln 0.3 0.0 0.3 1.0 0.08)
           (poly ink 0.3 0.04 0.86 0.2 0.3 0.48)
           (poly light 0.3 0.18 0.6 0.24 0.3 0.32)
           (disc 0.3 0.02 0.06)
           t)
          ;; other ages and worlds
          (:archer                           ; a bowman drawing his bow
           (disc 0.36 0.13 0.11)
           (poly ink 0.29 0.27 0.43 0.27 0.44 0.64 0.28 0.64)
           (ln 0.32 0.62 0.28 1.0 0.1) (ln 0.4 0.62 0.44 1.0 0.1)
           (ln 0.42 0.34 0.7 0.36 0.08)
           (ln 0.64 0.0 0.76 0.18 0.06) (ln 0.76 0.18 0.8 0.38 0.06) (ln 0.8 0.38 0.76 0.58 0.06) (ln 0.76 0.58 0.64 0.76 0.06)
           (ln 0.64 0.0 0.5 0.37 0.03 light) (ln 0.5 0.37 0.64 0.76 0.03 light)
           t)
          (:hero                             ; a cloaked figure, sword raised
           (poly light 0.3 0.26 0.46 0.26 0.4 0.98 0.12 0.98)
           (disc 0.42 0.12 0.11)
           (poly ink 0.35 0.27 0.5 0.27 0.52 0.64 0.33 0.64)
           (ln 0.38 0.62 0.32 1.0 0.1) (ln 0.47 0.62 0.53 1.0 0.1)
           (ln 0.5 0.32 0.64 0.36 0.08)
           (ln 0.62 0.42 0.84 -0.02 0.08)
           (ln 0.56 0.32 0.72 0.42 0.06)
           t)
          (:wizard                           ; a pointed hat, a robe and a staff with a light on it
           (poly ink 0.26 0.24 0.64 0.24 0.5 -0.06)
           (disc 0.45 0.32 0.09)
           (poly ink 0.36 0.38 0.56 0.38 0.7 1.0 0.22 1.0)
           (ln 0.56 0.46 0.78 0.5 0.07)
           (ln 0.8 0.1 0.8 1.0 0.06)
           (disc 0.8 0.08 0.1 light)
           t)
          (:troll                            ; a great hunched brute with a club
           (image-fill-polygon img (mapcar (lambda (p) (pt (car p) (cdr p))) (%gw-ellipse 0.44 0.52 0.24 0.3)) ink)
           (disc 0.62 0.22 0.11)
           (ln 0.34 0.74 0.3 1.0 0.16) (ln 0.54 0.74 0.58 1.0 0.16)
           (ln 0.58 0.46 0.74 0.6 0.12)
           (ln 0.74 0.66 0.92 0.02 0.16)
           (disc 0.9 0.06 0.1)
           t)
          (:wyvern                           ; wings spread, the tail behind
           (poly light 0.3 0.56 0.52 0.56 0.14 -0.02)
           (image-fill-polygon img (mapcar (lambda (p) (pt (car p) (cdr p))) (%gw-ellipse 0.46 0.62 0.22 0.11)) ink)
           (poly ink 0.38 0.58 0.62 0.58 0.66 -0.02)
           (ln 0.62 0.58 0.82 0.34 0.09)
           (poly ink 0.78 0.28 0.98 0.36 0.82 0.42)
           (ln 0.26 0.64 0.04 0.88 0.07)
           (ln 0.4 0.7 0.38 0.94 0.06) (ln 0.52 0.7 0.56 0.94 0.06)
           t)
          (:undead                           ; a skeleton with a spear
           (disc 0.42 0.12 0.11)
           (disc 0.39 0.1 0.03 light) (disc 0.46 0.1 0.03 light)
           (ln 0.42 0.22 0.42 0.62 0.05)
           (dotimes (i 3) (ln 0.34 (+ 0.32 (* i 0.09)) 0.5 (+ 0.32 (* i 0.09)) 0.04))
           (ln 0.42 0.62 0.34 1.0 0.05) (ln 0.42 0.62 0.52 1.0 0.05)
           (ln 0.36 0.28 0.3 0.56 0.04) (ln 0.48 0.28 0.6 0.46 0.04)
           (ln 0.62 -0.02 0.58 0.96 0.04)
           t)
          (:sheep                            ; a woolly sheep, bewildered
           (dolist (c '((0.32 0.5) (0.46 0.44) (0.6 0.5) (0.38 0.62) (0.54 0.62) (0.24 0.58) (0.66 0.6)))
             (disc (first c) (second c) 0.17))
           (disc 0.8 0.44 0.11 light)
           (ln 0.3 0.7 0.3 1.0 0.07) (ln 0.42 0.72 0.42 1.0 0.07) (ln 0.54 0.72 0.54 1.0 0.07) (ln 0.64 0.7 0.64 1.0 0.07)
           t)
          (t nil))))))

(defun gw-draw-symbol (img sym x y bw bh ink)
  "A NATO symbol in the box X, Y, BW x BH."
  (let ((th (max 1 (floor bh 8))) (x1 (+ x bw -1)) (y1 (+ y bh -1)))
    (cl::%frame-rect img x y bw bh ink th)
    (case sym
      ((:infantry :mech)
       (image-line img x y x1 y1 ink th) (image-line img x y1 x1 y ink th)
       (when (eq sym :mech) (%gw-oval img x y bw bh ink th)))
      ((:horse :recon) (image-line img x y1 x1 y ink th))
      (:armor (%gw-oval img x y bw bh ink th))
      (:artillery (image-disc img (+ x (/ bw 2.0)) (+ y (/ bh 2.0)) (* bh 0.18) ink))
      (:antitank (image-line img x y1 (+ x (floor bw 2)) y ink th) (image-line img (+ x (floor bw 2)) y x1 y1 ink th))
      (:engineer (image-fill-rect img (+ x (floor bw 4)) (+ y (floor bh 2)) (floor bw 2) th ink)
       (image-fill-rect img (+ x (floor bw 4)) (+ y (floor bh 3)) th (floor bh 3) ink)
       (image-fill-rect img (+ x (floor (* 3 bw) 4)) (+ y (floor bh 3)) th (floor bh 3) ink))
      (:hq (image-fill-rect img (+ x (floor bw 5)) (+ y (floor bh 4)) (floor bw 3) (floor bh 3) ink)))))

(defun %gw-oval (img x y bw bh ink th)
  (let ((ox (+ x (floor bw 4))) (oy (+ y (floor bh 3))) (ow (floor bw 2)) (oh (floor bh 3)))
    (cl::%frame-rect img ox oy ow (max th oh) ink th)))

(defun gw-side-colour (side)
  "The background of SIDE's counters: its :colour."
  (grog-colour (getf side :colour "#808080")))

(defun gw-side-ink (side)
  "The colour of the symbols and numbers on SIDE's counters: its :ink, or black or white, whichever shows."
  (let ((ink (getf side :ink)))
    (cond (ink (grog-colour ink))
          ((> (%gw-brightness (gw-side-colour side)) 150) (rgb 20 20 20))
          (t (rgb 245 240 225)))))

(defun gw-draw-counter (img e u x y size &optional stacked (style :nato))
  "Draw unit U's counter, SIZE pixels square, at X, Y, with a NATO symbol or (STYLE :PICTURES) a picture."
  (let* ((side (grog-side-spec e (grog-unit-side u)))
         (bg (gw-side-colour side))
         (ink (gw-side-ink side))
         (edge (cl::%shade bg 0.6))
         (th (max 1 (floor size 16))))
    (when stacked (image-fill-rect img (+ x (* 2 th)) (- y (* 2 th)) size size (cl::%shade bg 0.7))
          (cl::%frame-rect img (+ x (* 2 th)) (- y (* 2 th)) size size edge th))
    (image-fill-rect img x y size size bg)
    (cl::%frame-rect img x y size size edge th)
    ;; the symbol (or picture), with its size above it
    (let* ((bw (floor (* size 0.56))) (bh (floor (* size 0.34))) (bx (+ x (floor (- size bw) 2))) (by (+ y (floor size 5))))
      (unless (and (eq style :pictures)
                   (gw-draw-picture img (grog-get u :picture (grog-get u :symbol :infantry))
                                    (+ x (floor (* size 0.22))) (+ y (floor (* size 0.2))) (floor (* size 0.66)) (floor (* size 0.42))
                                    ink (%gw-mix ink bg 0.55)))
        (gw-draw-symbol img (grog-get u :symbol :infantry) bx by bw bh ink))
      (let ((n (count #\I (grog-unit-size u))) (k (max 1 (floor size 24))))
        (dotimes (i n)
          (image-fill-rect img (+ x (floor size 2) (* (- (* 2 i) (- n 1)) k 2) (- (floor k 2))) (+ y (* 2 th)) k (* 2 k) ink))))
    ;; the values along the bottom
    (let* ((text (grog-values u)) (k (max 1 (floor (* size 0.86) (* 4 (length text))))) (tw (- (* 4 k (length text)) k)))
      (gw-draw-text img (+ x (floor (- size tw) 2)) (- (+ y size) (* 5 k) (* 2 th)) text k ink))
    ;; steps left: a pip each, down the left side, on units that can take more than one loss
    (when (> (grog-unit-max-steps u) 1)
      (dotimes (i (grog-unit-steps u))
        (image-disc img (+ x (* 3 th)) (+ y (floor size 4) (* i (* 3 th))) th (if (< (grog-unit-steps u) (grog-unit-max-steps u)) (rgb 230 70 50) ink))))
    ;; spent this phase (in its own side's turn)
    (when (and (eq (grog-unit-side u) (grog-side e))
               (if (grog-moving-p e) (<= (grog-unit-mp u) 0) (or (grog-unit-attacked u) (grog-unit-fired u))))
      (image-disc img (- (+ x size) (* 3 th)) (+ y (* 3 th)) (* 1.5 th) (rgb 40 40 40)))))

(defun %gw-brightness (c)
  (let ((b (cl::%color-bits c))) (floor (+ (* 3 (floor b 65536)) (* 6 (mod (floor b 256) 256)) (mod b 256)) 10)))

(defmethod game-render ((w grognard) id img)
  (declare (ignore id))
  ;; the part of the map in view (see GAME-LAYOUT) fills the image; what lies outside it is drawn off the image
  (let* ((e (gw-engine w)) (pw (image-width img)) (ph (image-height img)) (o (gw-origin w))
         (vx (nth 4 o)) (vy (nth 5 o)) (ncols (nth 6 o)) (nrows (nth 7 o)))
    (image-fill-rect img 0 0 pw ph (rgb 20 18 14))
    (flet ((xi (i) (floor (* (- i vx) pw) ncols)) (yi (i) (floor (* (- i vy) ph) nrows)))
     (let ((m (min (- (xi (+ vx 1)) (xi vx)) (- (yi (+ vy 1)) (yi vy)))))
      (flet ((sx (square) (xi (- (grog-col square) 1))) (sy (square) (yi (- (grog-row square) 1)))
             (sw (square) (- (xi (grog-col square)) (xi (- (grog-col square) 1))))
             (sh (square) (- (yi (grog-row square)) (yi (- (grog-row square) 1))))
             (vis (square) (and (< vx (grog-col square) (+ vx ncols 1)) (< vy (grog-row square) (+ vy nrows 1)))))
        (flet ((cx (square) (+ (sx square) (/ (sw square) 2.0))) (cy (square) (+ (sy square) (/ (sh square) 2.0))))
          ;; the ground and the grid
          (maphash (lambda (square tid) (declare (ignore tid))
                     (when (vis square)
                     (gw-draw-terrain img e square (sx square) (sy square) (sw square) (sh square))
                     (let ((g (cl::%shade (grog-colour (getf (grog-terrain e square) :colour)) 0.78)))
                       (image-fill-rect img (sx square) (sy square) (sw square) 1 g)
                       (image-fill-rect img (sx square) (sy square) 1 (sh square) g))))
                   (grog-engine-terrain e))
          ;; roads
          (maphash (lambda (k kind)
                     (let* ((a (floor k 10000)) (b (mod k 10000)) (rt (cdr (assoc kind (grog-engine-road-types e))))
                            (wd (max 2 (floor (* m 0.07 (getf rt :width 2))))))
                       (image-line img (cx a) (cy a) (cx b) (cy b) (grog-colour (getf rt :edge)) (+ wd 2))
                       (image-disc img (cx b) (cy b) (/ (+ wd 2) 2.0) (grog-colour (getf rt :edge)))))
                   (grog-engine-roads e))
          (maphash (lambda (k kind)
                     (let* ((a (floor k 10000)) (b (mod k 10000)) (rt (cdr (assoc kind (grog-engine-road-types e))))
                            (wd (max 2 (floor (* m 0.07 (getf rt :width 2))))))
                       (image-line img (cx a) (cy a) (cx b) (cy b) (grog-colour (getf rt :colour)) wd)
                       (image-disc img (cx a) (cy a) (/ wd 2.0) (grog-colour (getf rt :colour)))
                       (image-disc img (cx b) (cy b) (/ wd 2.0) (grog-colour (getf rt :colour)))))
                   (grog-engine-roads e))
          ;; walls and fences along the sides of squares
          (maphash (lambda (square eds)
                     (dolist (ed eds)
                       (let* ((et (cdr (assoc (car ed) *grog-edge-types*))) (th (max 2 (floor m 9)))
                              (x0 (sx square)) (y0 (sy square)) (x1 (+ (sx square) (sw square))) (y1 (+ (sy square) (sh square))))
                         (multiple-value-bind (ax ay bx by)
                             (ecase (cdr ed) (:n (values x0 y0 x1 y0)) (:s (values x0 y1 x1 y1)) (:w (values x0 y0 x0 y1)) (:e (values x1 y0 x1 y1)))
                           (image-line img ax ay bx by (grog-colour (getf et :edge)) (+ th 2))
                           (image-line img ax ay bx by (grog-colour (getf et :colour)) th)
                           ;; the stones
                           (loop for i from 1 below 6
                                 do (image-disc img (+ ax (* i (/ (- bx ax) 6.0))) (+ ay (* i (/ (- by ay) 6.0))) (/ th 4.0)
                                                (grog-colour (getf et :edge))))))))
                   (grog-engine-edges e))
          ;; where the chosen unit can go
          (when (gw-reach w)
            (maphash (lambda (square v) (declare (ignore v))
                       (cl::%frame-rect img (+ (sx square) 2) (+ (sy square) 2) (- (sw square) 4) (- (sh square) 4) (rgb 250 220 90) (max 1 (floor m 18)))
                       (image-disc img (cx square) (cy square) (* m 0.07) (rgb 250 220 90)))
                     (gw-reach w)))
          ;; the last move or fight
          (let ((last (gw-last w)))
            (case (car last)
              (:move (let ((path (second last)))
                       (loop for (a b) on path while b
                             do (image-line img (cx a) (cy a) (cx b) (cy b) (rgb 255 255 255) (max 1 (floor m 20))))))
              (:fight (let ((square (second last)))
                        (cl::%frame-rect img (sx square) (sy square) (sw square) (sh square) (rgb 255 120 40) (max 2 (floor m 12)))))))
          ;; the counters
          (let ((done (make-hash-table)))
            (dolist (u (grog-alive e))
              (let ((square (grog-unit-square u)))
                (unless (or (gethash square done) (not (vis square)))
                  (setf (gethash square done) t)
                  (let ((shown (gw-shown-units w square)))
                    (when shown
                      (let* ((top (if (member (gw-selected w) shown) (gw-selected w) (car shown)))
                             (size (floor (* 0.74 (min (sw square) (sh square))))))
                        (gw-draw-counter img e top (+ (sx square) (floor (- (sw square) size) 2)) (+ (sy square) (floor (- (sh square) size) 2) (floor size 12))
                                         size (cdr shown) (gw-current-style w)))))))))
          ;; objectives: a disc in the colours of the side holding it
          (maphash (lambda (square o) (declare (ignore o))
                     (let* ((spec (grog-side-spec e (grog-control e square))) (r (* m 0.14)))
                       (image-disc img (- (+ (sx square) (sw square)) r 1) (+ (sy square) r 1) (+ r 1) (rgb 20 20 20))
                       (image-disc img (- (+ (sx square) (sw square)) r 1) (+ (sy square) r 1) r (grog-colour (getf spec :colour "#a0a0a0")))
                       (image-disc img (- (+ (sx square) (sw square)) r 1) (+ (sy square) r 1) (* r 0.4) (grog-colour (getf spec :ink "#ffffff")))))
                   (grog-engine-objectives e))
          ;; the attack being planned
          (when (eq (grog-engine-phase e) :combat)
            (when (gw-human-turn-p w)
              (dolist (square (grog-targets e))
                (cl::%frame-rect img (+ (sx square) 1) (+ (sy square) 1) (- (sw square) 2) (- (sh square) 2) (rgb 220 40 40) (max 1 (floor m 20)))))
            (when (gw-target w)
              (let ((square (gw-target w)))
                (cl::%frame-rect img (sx square) (sy square) (sw square) (sh square) (rgb 255 40 30) (max 2 (floor m 9))))
              (dolist (u (append (gw-attackers w) (gw-support w)))
                (let ((square (grog-unit-square u)))
                  (cl::%frame-rect img (+ (sx square) 1) (+ (sy square) 1) (- (sw square) 2) (- (sh square) 2) (rgb 255 160 40) (max 2 (floor m 12)))))))
          (when (gw-selected w)
            (let ((square (grog-unit-square (gw-selected w))))
              (when square (cl::%frame-rect img (sx square) (sy square) (sw square) (sh square) (rgb 255 255 255) (max 2 (floor m 10))))))
          (when (and (gw-show-cursor w) (gw-cursor w) (grog-on-map-p e (gw-cursor w)))
            (let ((square (gw-cursor w)))
              (cl::%frame-rect img (sx square) (sy square) (sw square) (sh square) (rgb 60 140 255) (max 2 (floor m 12))))))))))
  img)

;;; ---- the map in text ------------------------------------------------------------------------------------------

(defparameter *gw-text-pictures*
  '((:infantry . "♟") (:horse . "♞") (:artillery . "¤") (:armor . "■") (:mech . "▪") (:recon . "◦")
    (:antitank . "⊥") (:engineer . "Ψ") (:hq . "♜")
    (:archer . ")") (:hero . "♔") (:wizard . "Δ") (:troll . "Ω") (:wyvern . "Ж") (:undead . "†") (:sheep . "ω"))
  "The characters standing for the pictures in text.")

(defparameter *gw-text-symbols*
  '((:infantry . "X") (:mech . "X") (:horse . "/") (:recon . "/") (:armor . "O") (:artillery . "o")
    (:antitank . "^") (:engineer . "E") (:hq . "*")))

(defun %gw-mix (a b f)
  "Colour A moved fraction F of the way to B."
  (let ((x (cl::%color-bits a)) (y (cl::%color-bits b)))
    (flet ((ch (v s) (mod (floor v s) 256)))
      (rgb (round (+ (ch x 65536) (* f (- (ch y 65536) (ch x 65536)))))
           (round (+ (ch x 256) (* f (- (ch y 256) (ch x 256)))))
           (round (+ (ch x 1) (* f (- (ch y 1) (ch x 1)))))))))

(defun %gw-pad (s n) (if (>= (length s) n) (subseq s 0 n) (concatenate 'string s (make-string (- n (length s)) :initial-element #\Space))))

(defun gw-square-text (w square sw sh)
  "The text of square SQ (a list of SH strings, SW wide) and its colours and attributes: (values lines fg bg attr)."
  (let* ((e (gw-engine w)) (tr (grog-terrain e square)) (bg (grog-colour (getf tr :colour))) (fg (grog-colour (getf tr :ink)))
         (shown (gw-shown-units w square)) (attr 0) (o (grog-objective e square))
         (glyph (getf tr :glyph " ")) (lines nil))
    (if shown
        (let* ((u (if (member (gw-selected w) shown) (gw-selected w) (car shown)))
               (side (grog-side-spec e (grog-unit-side u)))
               (sym (or (and (eq (gw-current-style w) :pictures)
                             (cdr (assoc (grog-get u :picture (grog-get u :symbol :infantry)) *gw-text-pictures*)))
                        (cdr (assoc (grog-get u :symbol :infantry) *gw-text-symbols*)) "X"))
               (vals (format nil "~D-~D" (grog-attack u) (grog-defense u)))
               (more (if (cdr shown) "+" " ")))
          (setq bg (gw-side-colour side) fg (gw-side-ink side) attr +bold+)
          (setq lines (if (= sh 1)
                          (list (%gw-pad (format nil "~A~D~D" sym (min 9 (grog-attack u)) (min 9 (grog-defense u))) sw))
                          (list (%gw-pad (format nil "~A~A" sym (grog-unit-name u)) sw)
                                (%gw-pad (concatenate 'string (%gw-pad vals (- sw 1)) more) sw)))))
        (let* ((g (if (string= glyph " ") " " glyph))
               (row1 (cond ((= sw 3) (concatenate 'string " " g " "))
                           ((evenp (+ (grog-col square) (grog-row square))) (concatenate 'string g "  " g))
                           (t (concatenate 'string " " g "  "))))
               (row2 (cond ((grog-has-road-p e square) (if (= sw 3) "===" "===="))
                           ((= sw 3) "   ")
                           ((evenp (+ (grog-col square) (grog-row square))) (concatenate 'string "  " g " "))
                           (t (concatenate 'string g "   ")))))
          (when o (setq row1 (concatenate 'string "★" (subseq row1 1))))
          (when (and (gw-reach w) (gethash square (gw-reach w)))
            (setq bg (%gw-mix bg (rgb 250 220 90) 0.55) fg (rgb 60 40 0)
                  row1 (if (= sw 3) (concatenate 'string (subseq row1 0 1) "•" (subseq row1 2)) row1)
                  row2 (if (= sw 3) row2 (concatenate 'string (subseq row2 0 1) "•" (subseq row2 2)))))
          (setq lines (if (= sh 1) (list (%gw-pad row1 sw)) (list (%gw-pad row1 sw) (%gw-pad row2 sw))))
          (when o
            (let ((c (getf (grog-side-spec e (grog-control e square)) :colour)))
              (when c (setq fg (grog-colour c) attr +bold+))))))
    ;; highlights
    (when (eq (grog-engine-phase e) :combat)
      (when (and (gw-human-turn-p w) (member square (grog-targets e))) (setq bg (%gw-mix bg (rgb 220 40 40) 0.45)))
      (when (eql square (gw-target w)) (setq bg (rgb 230 40 30) fg (rgb 255 255 255) attr +bold+))
      (when (find square (append (gw-attackers w) (gw-support w)) :key #'grog-unit-square)
        (setq bg (%gw-mix bg (rgb 255 160 40) 0.6))))
    (let ((last (gw-last w)))
      (when (and (eq (car last) :fight) (eql square (second last)) (not (gw-target w))) (setq bg (%gw-mix bg (rgb 255 120 40) 0.5)))
      (when (and (eq (car last) :move) (member square (second last)) (null shown)) (setq bg (%gw-mix bg (rgb 255 255 255) 0.35))))
    (when (and (gw-selected w) (eql square (grog-unit-square (gw-selected w)))) (setq attr (logior attr +reverse+)))
    (when (and (gw-show-cursor w) (eql square (gw-cursor w))) (setq bg (rgb 70 140 255) fg (rgb 255 255 255)))
    (values lines fg bg attr)))

(defun gw-draw-text-map (w screen ix iy mw ih)
  "Draw the map in text in the MW x IH cells at the top left of the content area; returns the width used."
  (let* ((e (gw-engine w)) (cols (grog-engine-cols e)) (rows (grog-engine-rows e))
         (big (and (<= (* 4 cols) mw) (<= (* 2 rows) ih)))
         (sw (if big 4 3)) (sh (if big 2 1))
         (ncols (min cols (max 1 (floor mw sw)))) (nrows (min rows (max 1 (floor ih sh))))
         (vx 0) (vy 0))
    (multiple-value-setq (vx vy) (%gw-fit-view w ncols nrows))
    (setf (gw-origin w) (list 0 0 sw sh vx vy ncols nrows))
    (dotimes (r nrows)
      (dotimes (c ncols)
        (let ((square (grog-sq (+ 1 vx c) (+ 1 vy r))))
          (if (grog-on-map-p e square)
              (multiple-value-bind (lines fg bg attr) (gw-square-text w square sw sh)
                (loop for line in lines for k from 0
                      do (game-text screen (+ iy (* r sh) k) (+ ix (* c sw)) line fg bg attr (+ ix (* ncols sw))))
                ;; a wall or fence along the west or east side: a bar at that edge of the square
                (dolist (ed (grog-edges e square))
                  (when (member (cdr ed) '(:w :e))
                    (let ((col (+ ix (* c sw) (if (eq (cdr ed) :w) 0 (- sw 1))))
                          (ink (grog-colour (getf (cdr (assoc (car ed) *grog-edge-types*)) :colour))))
                      (dotimes (k sh)
                        (game-text screen (+ iy (* r sh) k) col (if (eq (cdr ed) :w) "▌" "▐") ink bg +bold+ (+ ix (* ncols sw))))))))
              (dotimes (k sh) (game-text screen (+ iy (* r sh) k) (+ ix (* c sw)) (make-string sw :initial-element #\Space)
                                         (tc :fg) (tc :bg) 0 (+ ix (* ncols sw))))))))
    (* ncols sw)))

;;; ---- the panel ------------------------------------------------------------------------------------------------

(defun %gw-wrap (text width)
  "TEXT broken into lines at most WIDTH long."
  (let ((lines nil) (line ""))
    (dolist (word (let ((ws nil) (start 0))
                    (loop for i from 0 to (length text)
                          do (when (or (= i (length text)) (char= (char text i) #\Space))
                               (when (> i start) (push (subseq text start i) ws))
                               (setq start (+ i 1))))
                    (nreverse ws)))
      (cond ((string= line "") (setq line word))
            ((<= (+ (length line) 1 (length word)) width) (setq line (concatenate 'string line " " word)))
            (t (push line lines) (setq line word))))
    (unless (string= line "") (push line lines))
    (or (nreverse lines) (list ""))))

(defun gw-unit-lines (w u width)
  "What the panel says about unit U."
  (let ((e (gw-engine w)))
    (append (list (list (format nil "~A  ~A ~A" (grog-unit-name u) (grog-unit-type-name u) (grog-unit-size u)) +bold+))
            (mapcar (lambda (l) (list l 0)) (%gw-wrap (grog-unit-long u) width))
            (list (list (format nil "~A  steps ~D/~D~:[~;  MP ~A~]" (grog-values u) (grog-unit-steps u) (grog-unit-max-steps u)
                                (and (eq (grog-unit-side u) (grog-side e)) (grog-moving-p e)) (let ((m (grog-unit-mp u))) (if (integerp m) m (format nil "~,1F" m))))
                        0))
            (let ((notes nil))
              (when (grog-unit-oos u) (push "Out of supply: half strength." notes))
              (when (grog-held-p e u) (push (format nil "In reserve until turn ~D." (getf (grog-unit-spec u) :release)) notes))
              (let ((hook (grog-hook e :unit-notes))) (when hook (setq notes (append notes (funcall hook e u)))))
              (mapcar (lambda (n) (list n +dim+)) notes)))))

(defun gw-odds-lines (w width)
  (let* ((e (gw-engine w)) (square (gw-target w)) (o (grog-odds e square (gw-attackers w) (gw-support w))))
    (declare (ignore width))
    (append (list (list (format nil "Attack on ~A" (grog-place e square)) +bold+))
            (mapcar (lambda (u) (list (format nil " ~A ~A ~A" (grog-unit-name u) (grog-unit-type-name u) (grog-values u)) 0))
                    (remove (grog-side e) (gw-shown-units w square) :key #'grog-unit-side))
            (list (list (format nil "~D to ~D: ~A~@[ (base ~A)~]" (getf o :att) (getf o :dfn) (getf o :label)
                                (and (getf o :shifts) (>= (getf o :col) 0) (nth (getf o :col) (grog-columns e))))
                        +bold+))
            (mapcar (lambda (s) (list (format nil " ~@D ~A" (car s) (cdr s)) 0)) (getf o :shifts))
            (when (getf o :backing)
              (list (list (format nil " firing back: ~{~A~^, ~}" (mapcar #'grog-unit-name (getf o :backing))) 0)))
            (list (list (format nil " with ~{~A~^, ~}" (mapcar #'grog-unit-name (append (gw-attackers w) (gw-support w)))) +dim+))
            (when (>= (getf o :final) 0)
              (list (list (format nil " die: ~{~A~^ ~}" (mapcar (lambda (r) (getf r :text)) (grog-outcomes e (getf o :final)))) +dim+))))))

(defmethod game-draw-text ((w grognard) screen ix iy iw ih)
  (case (gw-state w)
    (:choose (gw-draw-choose w screen ix iy iw ih))
    (:help (gw-draw-help w screen ix iy iw ih))
    (t (gw-draw-play w screen ix iy iw ih))))

(defun gw-draw-play (w screen ix iy iw ih)
  (let* ((e (gw-engine w)) (fg (tc :fg)) (bg (tc :bg)) (limit (+ ix iw))
         (layout (car (game-layout-cache w)))
         (mapw (if layout (+ (nth 3 layout) 1) (+ 1 (gw-draw-text-map w screen ix iy (max 8 (- iw *gw-panel-width* 1)) ih))))
         (tx (+ mapw 1)) (pw (max 10 (- iw tx 1))) (row 0) (sc (grog-engine-scenario e)))
    (flet ((line (text &optional (attr 0) (color fg))
             (when (< row ih) (game-text screen (+ iy row) (+ ix tx) text color bg attr limit))
             (incf row)))
      (line (grog-scenario-title sc) +bold+)
      (multiple-value-bind (date time) (grog-date e)
        (line (format nil "Turn ~D of ~D  ~A ~A" (grog-engine-turn e) (grog-turns e) date time)))
      (let ((side (grog-side e)))
        (line (cond ((grog-engine-over e) "The battle is over.")
                    (t (format nil "~A: ~A~A" (grog-side-name e side) (if (grog-moving-p e) "movement" "combat")
                               (cond ((null (gw-humans w)) "")
                                     ((member side (gw-humans w)) (if (cdr (gw-humans w)) "" " (you)"))
                                     (t " (computer)")))))
              +bold+ (grog-colour (getf (grog-side-spec e side) :colour))))
      (line (format nil "~{~A~^   ~}" (mapcar (lambda (s) (format nil "~A ~D VP" (grog-side-name e s) (grog-vp e s))) (grog-side-ids e))))
      ;; only part of the map shows: buttons to scroll it (dragging it, or Shift+arrows, do too)
      (when (gw-map-clipped-p w)
        (destructuring-bind (x0 y0 sw sh vx vy ncols nrows) (gw-origin w)
          (declare (ignore x0 y0 sw sh))
          (game-text screen (+ iy row) (+ ix tx) "Map" fg bg +dim+ limit)
          (let ((col (+ tx 4)))
            (dolist (b '(("◀" :map-left) ("▲" :map-up) ("▼" :map-down) ("▶" :map-right)))
              (setq col (game-button w screen ix iy row col (first b) (second b) limit)))
            (game-text screen (+ iy row) (+ ix col)
                       (format nil "~A-~A" (grog-square-name (grog-sq (+ vx 1) (+ vy 1))) (grog-square-name (grog-sq (+ vx ncols) (+ vy nrows))))
                       fg bg +dim+ limit)))
        (incf row))
      (incf row)
      (let ((objs nil))
        (maphash (lambda (s o) (push (cons s o) objs)) (grog-engine-objectives e))
        (dolist (p (sort objs #'< :key #'car))
          (line (%gw-pad (format nil "★ ~A ~D: ~A" (getf (cdr p) :name) (getf (cdr p) :vp) (grog-side-name e (grog-control e (car p)) :name)) pw)
                0 (grog-colour (getf (grog-side-spec e (grog-control e (car p))) :colour "#a0a0a0")))))
      (incf row)
      ;; the result, the attack being planned, an advance to decide, or the unit in question
      (let ((info (cond ((grog-engine-over e) (mapcar (lambda (l) (list l (logior +bold+ +reverse+))) (%gw-wrap (grog-engine-result e) pw)))
                        ((gw-waiting w) (loop for msg in (gw-waiting w) for first = t then nil
                                              append (mapcar (lambda (l) (list l (if first +bold+ 0))) (%gw-wrap msg pw))))
                        ((gw-nothing-to-attack-p w) (list (list "Nothing to attack." +bold+) (list "End the phase to go on." 0)))
                        ((gw-advance w) (list (list "The square is clear." +bold+)))
                        ((gw-target w) (gw-odds-lines w pw))
                        ((and (null (gw-selected w)) (gw-inspected w))
                         (multiple-value-bind (u k n) (gw-inspected w)
                           (append (gw-unit-lines w u pw)
                                   (when (> n 1) (list (list (format nil "~D of ~D here: click again for the next" (+ k 1) n) +dim+))))))
                        (t (let ((u (or (gw-selected w)
                                        (let ((square (or (and (gw-show-cursor w) (gw-cursor w)) (gw-hover w))))
                                          (and square (car (gw-shown-units w square)))))))
                             (and u (gw-unit-lines w u pw)))))))
        (dolist (l info) (line (%gw-pad (car l) pw) (cadr l)))
        (cond ((gw-waiting w)
               (game-button w screen ix iy row tx "Continue" :continue limit)
               (incf row))
              ((gw-advance w)
               (let ((col (game-button w screen ix iy row tx "Advance" :advance limit)))
                 (game-button w screen ix iy row col "Stay" :stay limit))
               (incf row))
              ((and (gw-target w) (not (grog-engine-over e)))
               (let ((col (game-button w screen ix iy row tx "Attack" :attack limit)))
                 (game-button w screen ix iy row col "Cancel" :cancel limit))
               (incf row))))
      (incf row)
      ;; the log, newest last, to fill what's left
      (let* ((room (max 1 (- ih row 3)))
             (lines (gw-log-text w pw))
             (total (length lines)))
        ;; scrolled back, the view stays on the same lines as new ones arrive
        (when (and (> (gw-log-back w) 0) (> (gw-log-lines w) 0)) (incf (gw-log-back w) (max 0 (- total (gw-log-lines w)))))
        (setf (gw-log-lines w) total (gw-log-room w) room (gw-log-width w) pw
              (gw-log-back w) (max 0 (min (gw-log-back w) (- total room))))
        (let* ((end (- total (gw-log-back w))) (start (max 0 (- end room))))
          (dolist (l (subseq lines start end)) (line l +dim+))
          (when (> total room)
            (setq row (max row (- ih 2)))
            (let ((col (game-button w screen ix iy row tx "Older" :log-older limit (= start 0))))
              (setq col (game-button w screen ix iy row col "Newer" :log-newer limit (= end total)))
              (game-text screen (+ iy row) (+ ix col)
                         (if (= end total) (format nil "log: ~D more" start) (format nil "~D-~D of ~D" (+ start 1) end total))
                         fg bg +dim+ limit)))))
      (let ((r (- ih 1)) (col tx))
        (unless (grog-engine-over e)
          (when (gw-human-turn-p w)
            (setq col (game-button w screen ix iy r col "End phase" :end-phase limit))))
        (setq col (game-button w screen ix iy r col (if (eq (gw-current-style w) :pictures) "NATO" "Icons") :style limit))
        (setq col (game-button w screen ix iy r col "Help" :help limit))
        (game-button w screen ix iy r col "New" :new limit)))))

(defun gw-draw-choose (w screen ix iy iw ih)
  (let ((fg (tc :fg)) (bg (tc :bg)) (limit (+ ix iw)) (row 0) (width (min 76 (- iw 4))) (sc (gw-scenario w)))
    (flet ((line (text &optional (attr 0))
             (when (< row ih) (game-text screen (+ iy row) (+ ix 2) text fg bg attr limit))
             (incf row)))
      (line "Grognard: battles on squares" +bold+)
      (line "Choose a battle and a side." +dim+)
      (incf row)
      (dolist (s *grog-scenarios*)
        (when (< row ih)
          (let ((col (game-button w screen ix iy row 2 (grog-scenario-title s) (cons :scenario s) limit (eq s sc))))
            (game-text screen (+ iy row) (+ ix col) (grog-scenario-subtitle s) fg bg +dim+ limit)))
        (incf row))
      (incf row)
      (when sc
        (line (format nil "~A: ~A" (grog-scenario-title sc) (grog-scenario-subtitle sc)) +bold+)
        (let ((budget (- ih row 6)))
          (dolist (p (grog-scenario-intro sc))
            (dolist (l (%gw-wrap p width)) (when (> budget 0) (line l)) (decf budget))
            (when (> budget 0) (incf row) (decf budget))))
        (let ((r (max row (- ih 4))) (sides (grog-scenario-sides sc)) (col 2) (k 1))
          (dolist (s sides)
            (setq col (game-button w screen ix iy r col (format nil "~D Play the ~A" k (getf s :name))
                                   (if (= k 1) :play-first :play-second) limit))
            (incf k))
          (setq col (game-button w screen ix iy r col "3 Two players" :two limit))
          (game-button w screen ix iy r col "4 Watch" :watch limit)
          (when (< (+ r 2) ih) (game-button w screen ix iy (+ r 2) 2 "Help: how to play" :help limit)))))))

(defparameter *gw-rules*
  '("HOW TO PLAY. Each turn every side takes a turn: first it moves, then it fights. Click one of your units: the squares it can reach are marked; click one to move there. A second click on a stack picks the next unit in it. When you are done moving, press E or [End phase]. Click any other unit, the enemy's too, to see its strengths beside the map (on a touch screen, or with the keyboard, this is how to look); click again for the next unit in the stack. When the map is too big for the window only part of it shows: drag it, use Shift and the arrows, or the arrow buttons beside it, to see the rest."
    "MOVING. Each unit has movement points (the last number on the counter). Terrain costs more to enter in woods, hills and marshes; a diagonal step costs half as much again, and roads cost half a point a square whichever way they run. A unit may always move one square. Entering a square next to an enemy unit (its zone of control) stops a unit, and it may not go from one such square straight to another, except where friends already stand. Only so many units may share a square."
    "FIGHTING. Click an enemy square next to your units: every unit that can join in is chosen (orange), and the odds are shown. Click your units to leave them out or put them back, then click the target again, press A, or [Attack]. Each square can be attacked once a turn, and each unit attacks once. Artillery in range adds its strength without being hurt; so does the defender's, up to a limit, against an assault."
    "THE ODDS. Attack strength against defence picks a column of the table (1:2 to 6:1), shifted for terrain and the battle's own rules; one die picks the result. A1, A2: the attacker loses steps. D1, D2: the defender does. DR: the defender retreats a square (if it can't, it loses a step instead). EX: both lose one. DE, AE: eliminated. A unit that loses a step is weaker (the pips on its counter); losing its last is destroyed. A cleared square may be taken: [Advance]."
    "SUPPLY AND SIGHT. A unit that can't trace a path to its side's supply edge free of enemy units and their zones moves and fights at half strength. In fog of war you see enemy units only within two squares (one into woods), and next to your own."
    "WINNING. Objectives (the stars, in the colours of whoever holds them) and losses score victory points; the battle's own page says what counts."))

(defun gw-draw-help (w screen ix iy iw ih)
  (let* ((fg (tc :fg)) (bg (tc :bg)) (limit (+ ix iw)) (width (min 90 (- iw 4))) (sc (or (and (gw-engine w) (grog-engine-scenario (gw-engine w))) (gw-scenario w)))
         (lines nil))
    (dolist (p (append *gw-rules* (and sc (cons (format nil "~A: ~A." (string-upcase (grog-scenario-title sc)) (grog-scenario-subtitle sc))
                                                 (grog-scenario-help sc)))))
      (setq lines (append lines (%gw-wrap p width) (list ""))))
    (let* ((page (max 1 (- ih 2))) (pages (max 1 (ceiling (length lines) page))))
      (setf (gw-help-page w) (min (gw-help-page w) (- pages 1)))
      (loop for l in (nthcdr (* page (gw-help-page w)) lines) for r from 0 below page
            do (game-text screen (+ iy r) (+ ix 2) l fg bg (if (and (> (length l) 0) (upper-case-p (char l 0)) (upper-case-p (char l (min 1 (- (length l) 1))))) +bold+ 0) limit))
      (game-text screen (+ iy ih -1) (+ ix 2) (format nil "Page ~D of ~D" (+ 1 (gw-help-page w)) pages) fg bg +dim+ limit)
      (game-button w screen ix iy (- ih 1) 20 "Back" :back limit))))

(define-game :grognard "Grognard" 'grognard "battles of squares and counters against the computer")
