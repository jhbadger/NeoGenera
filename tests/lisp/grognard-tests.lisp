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
                     (wm-handle-event wm (list :mouse :press
                                               (+ (window-x w) 1 x0 (* sw (- (grog-col square) 1 vx)))
                                               (+ (window-y w) 1 y0 (* sh (- (grog-row square) 1 vy))) 0 0)))))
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
            (dolist (pic '(:infantry :horse :artillery :armor :mech :recon :antitank :engineer :hq))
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
        (wm-feed wm "q")
        (is (null (find-game-window wm)))))))
