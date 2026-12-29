;;;; story.lisp -- everything that is said.
;;;;
;;;; A script is (name item...).  An item is a text, which nobody in the picture says; (who text...); (:view name) or (:song n).
;;;; Texts are broken into lines and pages while the game is built.

(in-package :gb-user)

(defparameter *story*
  '(;; ---- 1: Low Anwick ----
    (intro-1
     (:song 4) (:view village)
     "Seven bells ring at dusk in the vale of Orrin."
     "They ring because of the Hush, the pale mist that lies on the low ground and takes things from people."
     "First it takes a voice. Then a name. Then whoever is left."
     "In the village of Low Anwick, the bell is rung by old Tace and her apprentice, Wren."
     (tace "Pull with your legs, child, not your arms.")
     (wren "I have rung it for nine years, Tace. It likes me.")
     (tace "It likes nobody. It is a bell. That is why we can trust it.")
     (:song 5)
     (odo "Tace! Soldiers on the bridge road, with an ox wagon and chains.")
     (pell "By order of Regent Coyle, the bell of Low Anwick is needed in the capital.")
     (tace "And what is needed here, sergeant, when the sun goes down?")
     (pell "Candles, I should think. Take it down, lads.")
     (tamsin "I only came to sell eels. But I do hate a man in a clean helmet.")
     (wren "Odo. Hand me the big hammer."))
    (open-1
     (odo "They hold both sides of the stream. Let them come to us, then we take the bridge.")
     (tamsin "My bow cannot reach a man who stands right beside me. Keep them off my toes."))
    (boss-1 (pell "A bell girl and a gatekeeper. The Regent will laugh when I tell her."))
    (fall-1 (pell "The wagon... has already gone. You have won an empty tower."))
    (outro-1
     (:song 4) (:view village)
     "The soldiers run. The tower stands open to the sky, with nothing in it."
     (tace "They took it out by the back lane while you fought. Clever.")
     (tace "I shall ring the kitchen pans tonight. It may hold the mist a week. It may not.")
     (wren "Then I have a week to bring it home.")
     (odo "I have kept that gate for thirty years, and there is no more gate to keep. I am coming.")
     (tamsin "The wagon goes to the Marl ferry. I know the ferry. The ferry owes me money."))
    ;; ---- 2: the ferry ----
    (intro-2
     (:view river)
     "The river Marl, two days later. The bell of the ferry chapel is gone too."
     (tamsin "There. Our wagon is on the far landing, and they are loading the boat.")
     (:song 5)
     "A thin man in a white hood stands up from the reeds and holds out a slate."
     (perrin "(He writes:) I am Perrin. I keep the chapel. I kept it.")
     (perrin "(He writes:) The Hush came in the night they took our bell. It has my voice.")
     (wren "I am sorry. Can you travel?")
     (perrin "(He writes:) I can mend wounds. The handbell still sings, if I do not.")
     (odo "Their reeve holds the landing. Heavy armor, long spear.")
     (wren "Then we go round him, or through him. I only have to reach that boat."))
    (open-2
     (wren "I must stand on the landing myself. The planks with the flags.")
     (perrin "(He writes:) Stay by each other. Friends side by side strike truer."))
    (boss-2 (maddock "The landing is closed. The river is closed. Go home and be quiet."))
    (fall-2 (maddock "She only wants... an end to it. You will see."))
    (turn-2 (soldier "They are at the bridge! Ride them down from behind!"))
    (outro-2
     (:song 4) (:view river)
     "The boat with the bells is already a speck. But the ferryman, seeing Tamsin, finds that he has another boat."
     (tamsin "He says we are even now. We are not.")
     (perrin "(He writes:) One soldier told me something. All seven bells go to the foundry at Kell.")
     (odo "A foundry? What does one do with bells in a foundry?")
     (wren "One melts them, Odo."))
    ;; ---- 3: the wood ----
    (intro-3
     (:view wood)
     "The shortest way to Kell is through the Staghorn. Nobody takes the shortest way to Kell."
     (thale "Stop there. This is the stags' wood. I am Thale, and I speak for them, since they will not.")
     (wren "We only want to pass.")
     (thale "So did the soldiers. They are cutting oaks for the Regent's fires. Hundreds.")
     (tamsin "He is riding a stag. Is nobody going to say it?")
     (thale "Captain Crail leads them, and a mage with white hair. She sings, and the trees fall asleep.")
     (:song 5)
     (ilka "(far away, singing) Hush, leaf, and hush, bough...")
     (wren "She does not sound like a soldier. She sounds like somebody who wants to be stopped.")
     (thale "Help me stop her, then, and I will carry you to Kell."))
    (open-3
     (wren "The one with white hair, in violet. Do not hurt her. Let me stand beside her and talk."))
    (boss-3 (crail "More firewood! Come here and be counted!"))
    (fall-3 (crail "The trees... were not even... good oak..."))
    (talk-3
     (wren "You were singing the evening peal. My master taught me that one.")
     (ilka "It is the only song I know. I am Ilka. I rang the bell at Sarn, until I gave it to the Regent.")
     (wren "You gave it?")
     (ilka "She said that one great bell could end the Hush forever. I had lost a sister. I believed it.")
     (ilka "Then I heard her at night, talking to the mist. And I heard the mist answer.")
     (wren "Come with us. Ring for somebody else.")
     (ilka "...Yes. Yes, I think I will."))
    (outro-3
     (:song 4) (:view wood)
     "The axes stop. One by one, between the trunks, the stags come out to look."
     (thale "They say thank you. They also say that you smell of eels.")
     (tamsin "That is me.")
     (thale "I promised to carry you. I did not promise it would be comfortable."))
    ;; ---- 4: the foundry ----
    (intro-4
     (:song 5) (:view foundry)
     "Kell. The furnaces have not gone out for forty days. Six bells are one bell now, and the wagons have taken it south."
     (gudrun "You are late. I am Gudrun. I cast it for her. Finest thing I ever made, and I wish I had not.")
     (wren "Is it ours? Is Low Anwick in it?")
     (gudrun "In the lip. You can hear it if you know. But the seventh, the abbey bell, would not melt. I hid the mold, too.")
     (gudrun "With that mold I can make bells again. It is under this floor. I need time to raise it.")
     (odo "How much time?")
     (gudrun "How long can you stand in one place?")
     (odo "Lady, I am a gatekeeper.")
     (dray "Gudrun! Open up! The Regent wants the mold, and she did not say she wants you!"))
    (open-4
     (gudrun "Hold them for seven turns and I shall have it up. They will come by every door.")
     (odo "Two ways into this room, above and below. I will take one. Find me somebody for the other."))
    (boss-4 (dray "I taught you to pour, girl! I will teach you to burn!"))
    (fall-4 (dray "Ah. Let the fire... go out. It has been... so loud..."))
    (turn-4 (soldier "The south door is open! Get in behind them!"))
    (outro-4
     (:song 4) (:view foundry)
     "The floor groans, and the mold comes up on its chains, black and whole."
     (gudrun "There. Whatever she does with the big one, we can cast seven small ones again.")
     (wren "You said that the abbey bell would not melt.")
     (gudrun "So they threw it in the abbey lake. If you want to know why the Regent does all this, ask there. That is where the boy went in.")
     (wren "What boy?")
     (gudrun "Hers."))
    ;; ---- 5: the abbey ----
    (intro-5
     (:song 5) (:view abbey)
     "There is no bell left ringing in the vale. The Hush has come up out of the low ground, and it is walking."
     (perrin "(He writes:) Those are people. They were. I know that coat.")
     (wren "Can they come back?")
     (perrin "(He writes:) If somebody calls them by name. And if there is a bell to walk towards.")
     (abbot "Who is that? Who still has a name, here?")
     (abbot "Emric came to my school. He was seven. The bell rope broke, one night, and he went out to play in the white.")
     (abbot "His mother stood on the shore until spring. Then she stood up, and she was the Regent.")
     (wren "Abbot, let us pass. We want the bell in your lake.")
     (abbot "It is so quiet now. The King says that it must stay quiet."))
    (open-5
     (wren "The mist itself bites. Do not end a turn in it if you can help it.")
     (ilka "Their touch is a song, not a blow. Armor will not help. Perrin and I can bear it best."))
    (boss-5 (abbot "Give me your name, child. You will not miss it."))
    (fall-5 (abbot "Emric. That was it. His name was... tell her I remembered..."))
    (turn-5 (ilka "More of them, in the white! Close up!"))
    (outro-5
     (:view abbey)
     "They draw the seventh bell from the lake. It is small and green and has a crack in its lip."
     "Wren strikes it once with her hammer."
     (:song 4)
     "All over the marsh, the pale shapes stop, and turn their heads, like people who hear their mother at a door."
     (perrin "(He writes:) Look at them. Wren, look. They are all still there.")
     (ilka "The Great Bell will not end the Hush. It is one voice, not seven. It has nobody to answer it.")
     (ilka "If she rings it, everything that is in the mist will end. All of them. And her boy.")
     (wren "Does she know?")
     (ilka "The Quiet King told her that it will open the door. She believes him. I did."))
    ;; ---- 6: the Great Bell ----
    (intro-6
     (:song 5) (:view hall)
     "The capital. No dogs, no doors, no feet on the stairs. The Great Bell hangs in its hall like a held breath."
     (coyle "You are the ringer's girl. I took your bell. I am sorry. I would take it again.")
     (wren "Emric went out because a rope broke. He was seven. The Abbot remembered his name.")
     (coyle "Do not. Say it. To me.")
     (wren "If you ring that, he is gone. There is no door in it. The King wants the vale quiet, and we are the last noise.")
     (coyle "I have stood on that shore for eleven years. I will not stand there one night more.")
     (coyle "Guards. Keep them away from the rope."))
    (open-6
     (gudrun "It is a good bell. I am sorry it is such a good bell.")
     (wren "Everyone home, after this. Every one of us. Go."))
    (boss-6 (coyle "What would you have done? Tell me! What would you have done?"))
    (fall-6
     (coyle "He said... that he would give him back...")
     (:song 5)
     (king "I SAID THAT YOU WOULD HEAR HIM. YOU WOULD HAVE. ONCE.")
     (coyle "Emric. His name is Emric. Do you hear me? EMRIC!")
     (king "HOW LOUD YOU ALL ARE. COME, THEN. I WILL BE THE LAST THING THAT YOU HEAR.")
     (:song 7)
     (wren "So that is what a mist looks like when it is afraid. All of you, with me!"))
    (boss-7 (king "GIVE ME YOUR NAMES."))
    (fall-7 (king "...what... is that... sound..."))
    (outro-6
     (:song 4) (:view hall)
     "Quiet. The ordinary kind, with breathing in it."
     "The King is a little frost on the floor. But the Hush still stands at every window, and there are faces in it."
     (coyle "The rope is there. One pull, and there is no more mist, and nobody will be lost again. Never.")
     (coyle "Or break it, and cast your seven, and ring them every dusk until you die, and call them home, one at a time.")
     (coyle "I cannot choose. I have shown what I choose.")
     (gudrun "I can crack it with one good blow. Or you can ring it. You are the ringer.")
     (wren "..."))
    (end-ring
     (:view hall)
     "Wren takes the rope, and pulls with her legs, not her arms."
     (:song 1)
     "It is the most beautiful sound that anybody in the vale has ever heard. It goes on for a day."
     (:view dawn)
     "When it stops, the low ground is green to the river. There is no mist. There is nobody in it."
     (perrin "(He writes:) I listened for them. I will tell people that they were not afraid.")
     "The bell was never rung again. It never had to be. The children of Orrin play out late, and do not know why their grandmothers cry."
     "Wren still goes up the tower at dusk. She says it is for the view.")
    (end-break
     (:view hall)
     "Wren lifts her hammer. Nine years of evenings are in that swing."
     "The Great Bell breaks into seven pieces. Gudrun says that this was luck. It was not."
     (:song 6) (:view dawn)
     "They hang the new bells in autumn. That night, all seven ring together, and somebody walks out of the white with wet shoes, asking the time."
     "One or two come home each evening. It is slow. Every name has to be called."
     (perrin "I... beg your pardon. I seem to have... Oh. OH. Wren! Listen!")
     "In the first week of winter, a woman who was once the Regent stands on the abbey shore, and calls, and a boy of seven calls back.")
    (end-names
     "And those who carried the bells home:")
    (end-last
     (:song 6) (:view village)
     "At dusk, in Low Anwick, a hand takes the rope."
     (tace "With your legs, child.")
     (wren "I know, Tace."))
    (tale-wren (wren "Wren became Bellwarden of Orrin, and was late for supper for forty years."))
    (tale-odo (odo "Odo built a new gate at Low Anwick. It has never once been closed."))
    (tale-tamsin (tamsin "Tamsin bought the ferry. The old ferryman now owes her the river."))
    (tale-perrin (perrin "Perrin keeps the abbey school. There is a new rope, and a spare, and a spare for the spare."))
    (tale-thale (thale "Thale went back to the Staghorn, where the stags elected him, he says, to nothing in particular."))
    (tale-ilka (ilka "Ilka rings at Sarn again. Some evenings, a second voice sings the low part."))
    (tale-gudrun (gudrun "Gudrun signs her bells inside, where only the ringer sees. The mark says SORRY, and under it, LISTEN."))
    ;; ---- the fallen ----
    (last-wren (wren "Not yet... it is almost... dusk..."))
    (last-odo (odo "The gate... is yours now. Mind the hinge."))
    (last-tamsin (tamsin "Well. That was... a bad bargain."))
    (last-perrin (perrin "(The slate is blank. He is smiling.)"))
    (last-thale (thale "Let the stag go home. He knows... the way."))
    (last-ilka (ilka "I can hear her. She has kept... the low part..."))
    (last-gudrun (gudrun "Cast it thick... at the lip..."))
    ;; ---- cottages ----
    (visit-1 "An old woman presses a bottle into your hands. \"For the road. And for the bell.\"")
    (visit-2 "The smith's boy shows you how to roll with a blow. Defense goes up by 1.")
    (visit-3 "A retired soldier drills you in the yard till it hurts. Power goes up by 1.")
    (visit-4 "The eel smokers leave you two draughts and a strong smell.")
    (visit-5 "A bow hangs over the hearth, made of river reed and patience. \"Take it. He is not coming back for it.\" It is for Tamsin.")
    (gift-6 (gudrun "Wren. I had a little of the abbey bell left over. I made you this.") "Wren has the Dawn Hammer.")))

(defun wrapped (text wide)
  "TEXT as lines of at most WIDE letters."
  (let ((lines nil) (line ""))
    (dolist (w (words-of text))
      (when (> (length w) wide) (error "~S is longer than a line" w))
      (cond ((string= line "") (setq line w))
            ((<= (+ (length line) 1 (length w)) wide) (setq line (concatenate 'string line " " w)))
            (t (push line lines) (setq line w))))
    (nreverse (cons line lines))))
(defun pages (text wide high start)
  "The bytes of the pages of TEXT; each begins with START and ends with 4."
  (let ((lines (wrapped text wide)))
    (loop while lines
          append (append start
                         (loop repeat high for more on lines for line = (pop lines) append (append (map 'list #'char-code line) (list 10)))
                         (list 4)))))
(defun script-bytes (script)
  (append (loop for item in (cdr script)
                append (cond ((stringp item) (pages item 18 5 '(5)))
                             ((eq (car item) :view) (list 2 (view-number (cadr item))))
                             ((eq (car item) :song) (list 3 (cadr item)))
                             (t (loop for text in (cdr item) append (pages text 14 4 (list 1 (1+ (face-number (car item)))))))))
          (list 0)))
(defparameter *scripts* (mapcar #'script-bytes *story*))
(defun script-number (name) (or (position name *story* :key #'car :test #'same) (error "There is no script ~S" name)))
(defgbmacro script (name) (script-number name))
(defparameter *half* (loop with sum = 0 with all = (reduce #'+ *scripts* :key #'length) for s in *scripts* for i from 0 do (incf sum (length s)) when (> sum (/ all 2)) return i))
(defdata scripts-0 u8 (append (flat (subseq *scripts* 0 *half*)) (loop repeat 140 collect 0)))
(defdata scripts-1 u8 (append (flat (subseq *scripts* *half*)) (loop repeat 140 collect 0)))
(defdata script-at u16 (append (running (subseq *scripts* 0 *half*)) (running (subseq *scripts* *half*))) :near t)
(defconst +half+ *half*)
(deftexts face-names . #.(loop for (name) in *faces* collect (string-capitalize (string (case (face-number name) (14 "Quiet King") (15 "Soldier") (t name))))))
