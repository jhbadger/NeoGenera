;;;; story.lisp -- everything that is said in Snow Depth at Twinbrook, and its division into pages for the text box.

(in-package :gb-user)

;;; ---- laying out ------------------------------------------------------------------------------------------------------------------------

(defun wrap-words (text width)
  "TEXT as lines of at most WIDTH letters."
  (let ((lines nil) (line ""))
    (loop with start = 0
          for end = (position #\Space text :start start)
          for word = (subseq text start end)
          do (when (> (length word) width) (error "~S is too long for a line of ~D letters" word width))
             (cond ((string= line "") (setq line word))
                   ((<= (+ (length line) 1 (length word)) width) (setq line (concatenate 'string line " " word)))
                   (t (push line lines) (setq line word)))
          while end do (setq start (1+ end)))
    (nreverse (cons line lines))))

(defun text-pages (speaker text)
  "Pages of four lines.  The first letter of each says who speaks: @ nobody, A the first of *SPEAKERS*, and so on.  | ends a line."
  (let ((lines (wrap-words text (if speaker 13 18)))
        (mark (code-char (+ 64 (if speaker (1+ (or (position speaker *speakers*) (error "Who is ~S?" speaker))) 0)))))
    (loop while lines
          collect (let ((page (loop repeat 4 while lines collect (pop lines))))
                    (format nil "~A~{~A~^|~}" mark page)))))

;;; ---- the words -------------------------------------------------------------------------------------------------------------------------
;;; (name (speaker "text")...).  The speaker NIL is the story itself.  Each name becomes the constant +SAY-name+.

(defparameter *talks*
  '(;; what START says, one for each stage of the story; they must come first
    (goal-0 (tim "My father's ruler is on the rug. There's snow to measure."))
    (goal-1 (tim "The white board is out back, in the courtyard. Face it, and press A."))
    (goal-2 (tim "Those tracks in the snow go west, to the holly bush."))
    (goal-3 (tim "She's so cold. Home, now! In at the back door."))
    (goal-4 (tim "Is she awake? She's on the couch, in 2B."))
    (goal-5 (tim "Flour, butter and salmon from the Pike. And she said her favorite color was blue."))
    (goal-6 (tim "Somebody's at the door downstairs."))
    (goal-7 (tim "Mrs. Pell has the stairs. I should let her talk."))
    (goal-8 (tim "Tamsin heard it all. I have to go up to her."))
    (goal-9 (tim "The green notebook. She came along Ardennes Avenue. I'll try the storm drain there."))
    (goal-10 (tim "\"I put it in the little house.\" A little house, on a post?"))
    (goal-11 (tim "A little old lady who takes out what doesn't belong. With a SYSTEM. Oh. Oh, no."))
    (goal-12 (tim "L. Sartori, M.D. I have to ask her. My car is in the lot."))
    (goal-13 (tim "The drive is in Fergus's laptop, on Mrs. Pell's table. Find 031."))
    (goal-14 (tim "One table is left, past the Blank. The one that fills itself in."))
    (goal-15 (tamsin "Mr. Pym means to ring that bell."))
    (goal-16 (tamsin "I can hear her. Up. She's up at the top of the house!"))
    (goal-17 (tamsin "That's Denning's van. He's not taking her twice."))
    (goal-18 (tim "She's by the water, under the trees."))

    ;; ---- the third of December
    (prologue
     (nil "The third of December, eleven at night.")
     (nil "I put on my boots and went out to measure the snow, because my father would have."))
    (ruler (nil "You took your FATHER'S RULER! The inches are marked in his own ink.")
     (tim "He didn't trust the printed ones. A swings it. It clears snow, too."))
    (measure-first
     (tim "Seven and a quarter inches. 11:04 p.m., 27 degrees, calm.")
     (nil "Your measurements are saved. Any white board or logbook will do.")
     (tim "Wait. The data are wrong. That line of tracks...")
     (tim "Those are bare feet. They go west, to the holly."))
    (measured (nil "You measure the snow and brush the board. SAVED."))
    (no-ruler (tim "I can't measure snow without the ruler."))
    (find
     (tim "Hello? Ma'am? Can you hear me? I'm Tim. I live here.")
     (tamsin "...No hospital. They'll look. In the hospitals. Please.")
     (tim "Who will?")
     (tamsin "I came down... on the wrong foot.")
     (tim "She isn't shivering. It's when they STOP that you should worry.")
     (tim "All right. Here we go. Seventeen steps. I've counted them."))
    (bring
     (pell "You've got a girl there, Timothy. She's frozen. One of ours?")
     (tim "She was under the holly. She won't go to a hospital.")
     (pell "Up with her, then. I'll bring the broth and my good flannel. Don't stand there, dear, you're letting the heat out!"))
    (couch
     (nil "11:50 p.m., 93.4. At 12:20 she began to shiver, and I've never been so glad of anything.")
     (pell "Good. That's the engine turning over.")
     (tim "You're in an apartment in Rockville. I can get up right now, if you want.")
     (tamsin "If you get up, I'll freeze to death and haunt you.")
     (nil "By morning there were nine and a half inches, and a stranger awake on my couch."))

    ;; ---- provisions
    (list
     (tamsin "I'm Tamsin Bradshaw. I'm a pastry cook, and a good one. I'm not a stray.")
     (tim "I didn't think you were.")
     (tamsin "What did you put in this oatmeal?")
     (tim "Water?")
     (tamsin "You poor man. Get a pencil. FLOUR, the right kind. BUTTER. And SALMON, if it looks at you right.")
     (tim "(Blue. She said it in her sleep. Her favorite color is blue.)"))
    (not-yet (tamsin "Flour. Butter. Salmon. I can wait. I can't cook mustard."))
    (pell-shop (pell "Go under the tracks to the Pike, dear. And get the girl something warm to wear. Don't dither."))
    (pell-idle (pell "If you must dither, dear, dither somewhere warm."))
    (halcyon (nil "HALCYON PLACEMENT. Because no one should be alone. The gate is locked."))
    (flour (nil "You got the FLOUR. The right kind. There was another kind. You did not buy it."))
    (butter (nil "You bought BUTTER as though butter were being discontinued."))
    (fishman
     (tim "That one, at the back. It looked at me.")
     (fishman "Good eye. King. You having people over?")
     (tim "Yes. One.")
     (fishman "She a catgirl? My wife is. Take these scallops, too. Act like it's no big deal."))
    (fishman-2 (fishman "So how were the scallops? No, don't tell me. I'll be in trouble at home."))
    (salmon (nil "You got a side of SALMON, and six scallops."))
    (shopgirl
     (shopgirl "These sweatpants don't have a tail placket.")
     (tim "A what?")
     (shopgirl "*sigh* I'll get you the right ones. And the blue SWEATER? Good choice."))
    (shopgirl-2 (shopgirl "Did it fit? The sleeves are always too long."))
    (sweater (nil "You got the blue SWEATER. It wasn't on the list."))
    (feast
     (tamsin "What did you do? This is a list for a restaurant!")
     (tim "And this. You said blue. At four-thirty in the morning.")
     (tamsin "...Would you both please look out the window a minute?")
     (nil "Behind us there was a small sound, and then a long, long sigh. The scallops were gone.")
     (nil "A home-cooked meal! You have one more HEART."))
    (platform
     (nil "She got well. She scrubbed the stove, and she took the train to Baltimore, where she had a job and a key.")
     (nil "It was the right thing. I measured no snow.")
     (nil "Then I put on my coat. At two hundred and six steps, somebody was coming up the hill.")
     (tamsin "Where are you going?")
     (tim "Baltimore.")
     (tamsin "What for?")
     (tim "Fire. I should have shouted. I don't want you to go.")
     (tamsin "I don't like you none, Timothy Brock. Not one little bit.")
     (nil "On her island they say it backward. I'd worked that out by then."))

    ;; ---- the thirtieth of December
    (lorraine
     (lorraine "Mr. Brock? I'm Lorraine Tate, from Halcyon. We're looking for a young woman. She isn't well.")
     (lorraine "Sometimes they attach themselves to someone. It feels wonderful. But it isn't real. It's a symptom.")
     (tim "I'm a statistician. I'd be interested to see your data.")
     (lorraine "I'm... sorry?"))
    (marjorie
     (pell "Is that a fruit basket? I can't have pears.")
     (lorraine "Ma'am, have you seen this girl?")
     (pell "That's Marjorie Tull, from the bindery. She's put on weight. Do you know what a tapeworm is, young man? I've got slides.")
     (nil "It took her eleven minutes. By the end, the young man had been under her sink.")
     (lorraine "She has a sister, Mr. Brock. Ask her what she did to her sister.")
     (pell "That's a wicked woman, Timothy. Go up. She'll have heard."))
    (thirty
     (tamsin "It was a study. Sixty-four of us. A shot every Monday, to make us bond with somebody. They meant to sell it.")
     (tamsin "I was number thirty. My sister Kerensa was thirty-one. She has a bad heart.")
     (tamsin "She went down at supper. They said she'd signed a paper and left. I never saw her again.")
     (tamsin "A nurse kept an honest book. I took it and went out the window. I hid it... in a little house. I was like a giant.")
     (tamsin "So is it me that loves you, Tim? Or is it the needle?")
     (tim "...I don't know. I can't tell yet.")
     (tamsin "Thank you. If you'd said you were sure, I couldn't have stood it.")
     (nil "You strap on a HEADLAMP. Now you can go down into the dark. Halcyon's men are in the streets: watch out."))
    (thirty-2 (tamsin "I'll be at Mrs. Pell's, till I'm sure. It's seventeen steps."))
    (ball (nil "You found a TENNIS BALL! B throws it. It flies over water, and it comes back."))
    (thermos (nil "You found a steel flask of real coffee! You have one more HEART."))
    (raccoon-sign (nil "Scratched into the wall: HE HAS TEETH. Below, smaller: THEY AREN'T HIS."))
    (drain-sign (nil "COUNTY STORM SEWER. Doors marked with a pupil open for whatever hits it."))
    (sock
     (nil "One gray SOCK, stiff with ice.")
     (tim "\"I had socks on when I started.\" She came this way! The ladder should come out near the corner."))
    (library-empty (tim "A Little Free Library. Take a book, leave a book. She was holding on to a house..."))
    (library
     (tim "It's dark, and there's snow in my eyes, and I'm holding on to a house. A SMALL house.")
     (tim "It's empty. Somebody has been here and dusted. Who looks after it?"))
    (neighbour (neighbour "Mind the drain. I think there's something living in it."))
    (neighbour-2
     (neighbour "The box? I only put it up. A lady comes on Saturdays and takes out what doesn't belong. Little old thing. She's got a system."))
    (catalogued
     (pell "A green one? With a coffee ring? Oh, my stars. Oh, you poor children.")
     (pell "It was in with the Pattersons. I couldn't throw it out. So I CATALOGUED it. Under Manuscripts, Unidentified."))
    (notebook
     (nil "Fri. Oct 9. 031 down in dining room. Shock x3. Rhythm back 6:58.")
     (nil "White van, 9:20 p.m. I held her hand down the elevator. She has a good strong grip.")
     (nil "She was ALIVE when she left here. I want that written down somewhere.")
     (tamsin "She's got a grip like a crab. She'd never let go of anything.")
     (nil "There is hope. You have one more HEART."))
    (tamsin-pell (tamsin "There were three names on the paper, Tim. The first was L. Sartori. That's your doctor."))

    ;; ---- New Year
    (car (tim "It's staying where it is. Nobody has plowed the lot."))
    (car-go (tim "Garrett Park. I'd worked out what to say. I had it in three parts."))
    (fig (nil "A fig tree, in three quilts and a Santa hat. It looks like it's being held hostage."))
    (sartori
     (sartori "She has told you. Good. Then come in and shout at me. I have waited since September.")
     (sartori "I was the safety board. I saw the bad rhythms. I resigned, and I was so proud! And I did not pick up the telephone.")
     (tim "The nurse wrote it down. Kerensa had a pulse. She was fighting the tube.")
     (sartori "FIGHTING it? But this is not a dead girl! Where is she?")
     (tim "I don't know. But Tamsin took a copy of their server.")
     (sartori "Then we go. Andiamo! I will drive. Do not look at the hole in the floor."))
    (sartori-2 (sartori "First we write down what we will look for. THEN we look. I want it so clean you can eat from it."))
    (fergus (fergus "The password was kingfisher1. I despair of people. Sit down, Tim. In you go."))
    (pym (pym "Walter Pym, attorney. She's a grown woman. She can leave any place by saying so. All she needs is for somebody to come and ask."))
    (tamsin-find (tamsin "I wrote us a plan. It's one line. FIND 031."))
    (plug (tim "All those columns. All that silence, and somebody in there trying to say something."))
    (subjects (nil "SUBJECTS. 031. Age 26. Status: WITHDRAWN. Reason: subject choice."))
    (visits (nil "VISITS. 031: nothing after the ninth of October."))
    (labs (nil "LABS. 031: nothing after the ninth of October."))
    (dosing (nil "DOSING. 031: nothing after the ninth of October."))
    (adverse (nil "ADVERSE EVENTS. 09-OCT. 031. Anxiety episode. Mild. Resolved.")
     (tim "Someone went through these one by one and made her disappear."))
    (blank-gone (tim "The hole is there because of what would have been in it. Now. Which table did they forget?"))
    (patches
     (nil "PATCHES. 211 million rows. Nobody was ever meant to look at it.")
     (tim "Each of them wore a patch that listened to her heart. It fills ITSELF in.")
     (nil "SELECT 031, after the ninth of October... 13,104 rows."))
    (heart
     (tim "That's her heart.")
     (tamsin "Why's it go up and down?")
     (tim "That's morning. That's when she wakes up. Forty-six of them.")
     (tamsin "And there, every day at five. That's her scales. She's SINGING.")
     (tamsin "But those patches itch. They only last a week. Somebody would have to mail her new ones...")
     (nil "SUPPLIES. 12-OCT. Cardiac patch, 4. Ship to: CATOCTIN REST, Thurmont, Maryland."))
    (convoy
     (nil "Sunday, the third of January. Fifty miles, in a car with a top speed of fifty-one.")
     (tamsin "What if she doesn't want to see me?")
     (tim "I've seen her heart. I'm making an inference.")
     (nil "You are TAMSIN now, and you have brought your ROLLING PIN."))

    ;; ---- Catoctin Rest
    (bell
     (pym "Everyone is to be extremely polite. I'd like very much to ring that bell.")
     (nil "*DING*")
     (pym "After you, Ms. Bradshaw. We'll have a word with the manager. Denning's men, I'm afraid, are not in a mood to talk."))
    (sartori-3 (sartori "I have the car running. If I stop it, it will not start."))
    (tim-3 (tim "I've got the cake. Go and get your sister."))
    (loomis
     (loomis "They said she'd had a breakdown. They said there wasn't anyone.")
     (tamsin "Did she ask for someone?")
     (loomis "Every day. She said she had a sister who bakes.")
     (loomis "Third floor. The keys are about the house. I... I think I'll go and stand somewhere else."))
    (loomis-2 (loomis "I've lain awake, you know. Since October."))
    (rest-sign (nil "VISITING HOURS: ASK AT THE DESK. Someone has written under it: NOBODY ASKED."))
    (scone (nil "You found a tin of your own biscuits. Tim packed them. You have one more HEART."))
    (kerensa
     (kerensa "You're not here. They've got me on so many pills.")
     (tamsin "I'm here.")
     (kerensa "You signed a paper. You didn't leave a number.")
     (tamsin "They told me YOU did. I looked for you. I went out a window! I thought you were dead!"))
    (sisters
     (kerensa "You're ugly. Oh my Lord. You're as ugly as you ever were, Tam.")
     (pym "Miss Kerensa, one question, for the record. Would you like to stay here, or would you like to leave?")
     (kerensa "I've been practicing. Nobody ever asked. ...I'd like to LEAVE.")
     (kerensa "And who's that skinny fellow in the hall with a cake?")
     (tamsin "That's Tim. He found you in the numbers.")
     (kerensa "Ain't he ugly."))
    (van
     (denning "Ms. Bradshaw! Thirty-one is not well. She is coming with us.")
     (tamsin "Her name's KERENSA."))
    (van-gone
     (denning "The numbers... the numbers were mistaken...")
     (tamsin "Get in the car, Kerry. Mind the hole."))
    (peacocks
     (nil "Kerensa got well, on a ward with a door made of glass. But Tamsin still slept downstairs.")
     (nil "Then one gray Sunday she took me to see a room that was painted while its owner was away.")
     (tamsin "Maybe somebody did come in and paint me. I'm not going to be mad at the gold for the rest of my life.")
     (nil "She wrote it on a recipe card. If the drug works: I'm staying. If it does not: I'm staying. If they can't tell: I'm staying."))
    (envelope
     (nil "In February they opened the envelope. Eleven of thirty-two had bonded on the drug. And on the water, ten.")
     (sartori "It does nothing. It never did.")
     (tim "It's just such a lovely null.")
     (tamsin "So it was me. It was me all along."))

    ;; ---- the first of April
    (basin-pell (pell "Go on, dear. We'll be right behind you, not listening."))
    (basin-mother (mother "I flew six hundred miles, Timothy. Don't you look at me like that."))
    (basin-fergus (fergus "It's a public footpath. We're just a crowd of folk who happen to be here at dawn."))
    (basin-priya (priya "Breathe, Tim. In, then out."))
    (basin-sartori (sartori "As a cardiologist I can tell you: this is not a resting rate."))
    (basin-kerensa (kerensa "I didn't tell her! I never said a word! Here, have a bun."))
    (none
     (tamsin "Oh. They went and did it. All of them, in one night.")
     (tamsin "You owe me a dollar.")
     (tim "I've got it here. Tamsin...")
     (tim "I don't want to marry you. None."))
    (blossoms
     (tamsin "Well, that's good. 'Cause I wouldn't have you. I wouldn't have you if you were the last man on this earth.")
     (tamsin "No. No, no, no, no. Give it here.")
     (tamsin "Look at that. It's snowing. Aren't you going to measure it?")
     (tim "Not today."))
    (remarks
     (nil "April 1, 7:00 a.m. Did not measure. Peak bloom.")
     (nil "Paid out $1.00.")
     (nil "She said no."))
    (credits
     (nil "SNOW DEPTH AT TWINBROOK after the novel by VIOLET G. SMITH")
     (nil "Made with the Game Boy Tool Kit of NeoGenera.")
     (nil "The places are real. The people are not. The blossoms bloom when they like.")
     (nil "THE END"))
    (fall (nil "The cold gets into your bones. You turn back, and warm up."))))

(defmacro define-talks ()
  "The constants +SAY-...+, the pages, and where each talk starts and ends."
  (let ((pages nil) (starts (list 0)))
    (dolist (talk *talks*)
      (loop for (speaker text) in (cdr talk) do (setq pages (append pages (text-pages speaker text))))
      (push (length pages) starts))
    `(progn
       ,@(loop for (name) in *talks* for i from 0 collect `(defconst ,(intern (format nil "+SAY-~A+" name)) ,i))
       (deftexts pages ,@pages)
       (defdata talk-start u16 ',(nreverse starts)))))
(define-talks)

(defun say (name) (or (position name *talks* :key #'first :test #'string=) (error "Nobody says ~S" name)))
