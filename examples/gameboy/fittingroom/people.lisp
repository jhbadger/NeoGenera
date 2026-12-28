;;;; people.lisp -- the fourteen people who want her somewhere, what everything is called, and all the words of the game.
;;;;
;;;; What the people say is from the Fitting Room of RetroUI (doll-rules.js).

(in-package :gb-user)

(defparameter *occasions*
  ;; name in the list, whole name, who asks, where, the Style for the fifth star; what they say; four wishes, each with a test of the
  ;; game's language (see DEFWISHES); and what they say to five stars, to three or four, and to fewer
  '(("Swim" "A swim before lunch" "Natsuki" 1 4
     "Sea's flat, sun's out. Swimsuit. Something on your head, or you'll burn, and something you can kick off your feet. And leave the necklaces at home: I'm not diving for one again."
     ("a swimsuit" (and (on swim) (off top) (off bottom) (off outer)))
     ("a hat" (kind hair hat))
     ("shoes to kick off" (or (cut shoes sandal) (cut shoes flipflop) (cut shoes mule)))
     ("no jewellery" (and (off pendant) (off jewel) (off wrist)))
     "Perfect. Last one in buys lunch. Go!"
     "That'll do. You can swim in most of it."
     "Are you coming in, or are you here to watch?")
    ("Sunset" "Photos at sunset" "Aya" 1 11
     "Golden light, babe, and forty minutes of it. I want BOLD. I want a skirt the wind can play with, and dark glasses, and something on your ears that catches the sun."
     ("a bold look" (look bold))
     ("a skirt or a dress" (skirted))
     ("dark glasses" (or (cut specs shades) (cut specs heartshades) (cut specs cateye)))
     ("earrings" (on ears))
     "Don't move. DON'T MOVE. That's the one. That's the cover."
     "Nice. Chin up. I can work with it, and crop the rest."
     "The sea looks good. Let's get one of just the sea.")
    ("Poetry" "Yui's poetry reading" "Yui" 2 9
     "It's only six people and a microphone. Could you wear something cute, so there's one friendly thing to look at? A skirt or a dress. Pink, if you have it, it's a poem about blossom. And quiet shoes: the floor's very loud."
     ("a cute look" (look cute))
     ("a skirt or a dress" (skirted))
     ("something pink" (colored 2))
     ("quiet shoes" (kind shoes flat))
     "I read the whole thing to your dress. I didn't stop once!"
     "You came! You look lovely. I only lost my place twice."
     "Oh! You're... here. That's the main thing. Thank you.")
    ("Cafe shift" "First cafe shift" "Momo" 2 6
     "Nothing fancy! It's hot milk and running about. Flat shoes, hair tied up out of the cakes, shoulders covered, and nothing long round your neck. The steamer's eaten two scarves."
     ("flat shoes" (kind shoes flat))
     ("hair tied up" (hair-tied))
     ("shoulders covered" (covered))
     ("a bare neck" (and (off scarf) (off pendant) (off jewel)))
     "Oh, you're a natural. You look as if you've always been here!"
     "Good! Very good! I've got an apron for the rest of it."
     "Um. Maybe you could do the till today. Behind the till.")
    ("PJ party" "Mika's pyjama party" "Mika" 3 6
     "Pyjamas! Proper ones, or a nightie, I don't mind. Slippers, the floor's freezing. No make-up, we're doing face masks. And put something silly in your hair, I'm wearing antlers."
     ("nightwear" (in-nightwear))
     ("slippers" (or (cut shoes bunnyslipper) (cut shoes mule)))
     ("no make-up" (off face))
     ("hair decoration" (on hair))
     "You win. You win the pyjama party. I didn't say it was a contest. It was a contest."
     "Aww! Get under the blanket, the film's starting."
     "Did you come straight from WORK? Borrow my bear one.")
    ("Bank call" "A call with the bank" "Ms. Kanzaki" 3 5
     "They will see you from the waist up. So: a good blouse, and pearls. From the waist down I don't care. Be comfortable. Pyjamas. Slippers. I have done this for thirty years."
     ("a blouse or silk" (or (cut top blouse) (cut top silk)))
     ("pearls" (or (is-on jewel j-pearlstrand) (is-on ears j-pearls)))
     ("pyjama bottoms" (or (cut bottom pjlegs) (cut bottom pjshorts)))
     ("slippers" (or (cut shoes bunnyslipper) (cut shoes mule)))
     "They lent me double. Don't stand up."
     "Acceptable. Keep the camera where it is."
     "I told them the line was bad. It seemed kindest.")
    ("Haruka's" "Haruka's wedding" "Mum" 4 10
     "Not white, dear, it's her day. Something elegant, with your shoulders covered, it's a church. And a hat or something pretty in your hair: your aunt's going to wear the big one."
     ("not white" (not-white))
     ("an elegant look" (look elegant))
     ("shoulders covered" (covered))
     ("a hat or hairpiece" (on hair))
     "Oh, you look beautiful. Haruka asked who you were. I said: mine."
     "Very nice, dear. Sit on the end, you'll be in the pictures."
     "Well. We'll sit behind a pillar, shall we? I like a pillar.")
    ("Her own" "Her own wedding" "The old lady with the dog" 4 14
     "The dress, the veil, and flowers to hold: that's the easy part. But you need something blue, dear. It's bad luck without. Nobody said where. My garter was dyed in the sink that morning."
     ("a wedding dress" (cut top wedding))
     ("a veil" (cut hair veil))
     ("flowers" (cut bag bouquet))
     ("something blue" (colored 1))
     "There. Now I'm crying, and the dog's crying. Off you go, dear."
     "Lovely. But I'd feel happier if you'd done all of it."
     "It's very modern, dear. I'm sure it's very modern.")
    ("Bookshop" "The bookshop job" "The bookseller" 5 10
     "The interview's at ten. We're not a smart shop, but my mother will be there, and she is. Elegant, please. No bare middles. Bring a bag, there's a lot of paperwork. And she trusts people in glasses."
     ("an elegant look" (look elegant))
     ("no bare middle" (and (on top) (not (kind top bare-middle))))
     ("a bag" (and (on bag) (not (cut bag umbrella)) (not (cut bag bubble)) (not (cut bag bouquet))))
     ("glasses" (or (cut specs round) (cut specs square) (cut specs cateye)))
     "Mother said 'Hm.' She's never said 'Hm' to anyone. Start Monday."
     "She liked the shoes. Could you start on Saturdays?"
     "We'll... write to you. It's a nice long letter we do.")
    ("Fun run" "The fun run" "Natsuki" 5 8
     "Five K, for the cats' home. Something sporty that you can actually run in: trainers, shorts or trousers, hair out of your face. No bag. I've seen people run with a bag. It's awful."
     ("a sporty look" (look sporty))
     ("trainers" (or (cut shoes sneakers) (cut shoes hightops)))
     ("shorts, hair tied" (and (kind bottom trousers) (hair-tied)))
     ("no bag" (off bag))
     "Look at you! I'm scared! I'm not scared. Stretch. I'm scared."
     "You'll get round. Stay left, and don't talk to the mascot."
     "The cats will know you tried. Want to hold the water?")
    ("Dinner" "Dinner by the river" "Ren" 6 13
     "It's the place with the tablecloths. I've been told I'm wearing a tie. I'd never say what you should wear. But a dress, and heels, and that lipstick, and I'd forget how to order. Bring a small bag, they've tiny tables."
     ("a dress" (and (off bottom) (off swim) (skirted)))
     ("heels" (kind shoes heels))
     ("lipstick" (or (is-on face k-boldlip) (is-on face k-glam)))
     ("a small bag" (or (cut bag clutch) (cut bag cross)))
     "I had a line. I've had it since Tuesday. It's gone. Hello."
     "You look wonderful. I'll have the... whatever you're having."
     "You look comfortable! That's good. The soup's good here, too.")
    ("Parade" "The costume parade" "Kenji" 6 12
     "Costumes only! It has to be COSPLAY, not just colourful, they check at the rope. A whole matching set gets you a torch. And wear something on your head, it's how the judges count us."
     ("a cosplay look" (look cosplay))
     ("a whole set" (wears-set))
     ("something on head" (on hair))
     ("shoes" (on shoes))
     "They gave you TWO torches! I've been coming for six YEARS!"
     "That's so good. Stand by me. No, in front. You raise the average."
     "It's, um. 'Civilian number four'? No, it's great! Great detail!")
    ("Umbrella" "No umbrella" "Goro" 7 10
     "It's coming down in ropes out there, and I sold the last umbrella to a man with two. Coat, done up. Boots. Something on your head with a brim. And don't wear white under it. Trust me. I sell white."
     ("a coat" (kind outer coat))
     ("boots" (kind shoes boots))
     ("a hat with a brim" (kind hair brim))
     ("no white underneath" (not-white))
     "Dry as a biscuit! Walk up and down outside. You're an advert."
     "You'll do, if you run. Mind the one by the bakery, it's deep."
     "I've a bin bag. It's a GOOD bin bag. I can cut you a neck.")
    ("Snow" "Snow before brekkie" "Mika" 8 10
     "It SNOWED! Get up! Big coat, scarf, boots, and cover your LEGS, I mean it, you were in bed for a week last time. I've got a carrot and two buttons. We need to get there before the dog does."
     ("a warm coat" (cut outer woolcoat))
     ("a scarf" (or (cut scarf knitscarf) (cut scarf plaidscarf)))
     ("boots" (kind shoes boots))
     ("warm legs" (warm-legs))
     "You look like the top of a cake! Come on, come ON!"
     "Okay, that's nearly sensible. Hop up and down when it hurts."
     "You'll freeze! You'll freeze, and I'll have to tell Mum!")))

;;; ---- lists ---------------------------------------------------------------------------------------------------------------------------------
;;; Everything that can be chosen is a line of a list.  A section has a heading and some lines.

(defparameter *hairdos* '("Long" "Waves" "Half up" "Bob" "Pixie" "Curls" "Ponytail" "Twin tails" "Braids" "Bun"))
(defparameter *hairs* '(("Black" "#2c2834" "#16141c") ("Dark blue" "#2a3466" "#141a3a") ("Chestnut" "#6a3a22" "#3a1c10") ("Auburn" "#94402a" "#561e14") ("Copper" "#cc6a30" "#823c18") ("Honey" "#d8a050" "#94642a")
                        ("Platinum" "#f0dfb4" "#b49a64") ("Silver" "#c8ccda" "#84889c") ("Pink" "#f098c0" "#b05484") ("Cherry" "#c22a48" "#74142a") ("Violet" "#8a5ac0" "#50307c") ("Teal" "#2f9c98" "#185c60")))
(defparameter *skins* '(("Fair" "#f8e0cc") ("Light" "#f0cca8") ("Golden" "#e0b48c") ("Olive" "#c89870") ("Brown" "#a87850") ("Deep" "#7c5238")))
(defparameter *eyes* '(("Brown" "#8a4a26") ("Blue" "#3a7ad8") ("Green" "#3a9a5a") ("Violet" "#8a4ad0") ("Amber" "#d08a20") ("Grey" "#7a8a9a")))
(defparameter *outfit-names*
  '("First day" "The old U" "Heart set" "Bow set" "Pearl set" "Red set" "Team set" "Dbl. denim" "Yel. plaid" "Office" "Picnic" "Autumn" "Grid" "Rainy Mon." "Puddles" "Leather"
    "First snow" "Beach day" "Riviera" "Ribbon Caf" "Sakura" "Alice" "Wedding" "Stewardess" "Seren" "Pastel" "Sleepover" "Sunday" "Santa" "Rudolph" "Ugly knit" "O Xmas" "Hitomi"))
(defparameter *looks-lines* '("Wear one" "Wear two" "Wear three" "Keep one" "Keep two" "Keep three"))
(defparameter *menu-lines* '("Ask them!" "Read again" "Go out" "Surprise!" "Style sums" "Undo" "Undye all" "All off" "Title"))

(defparameter *sections*                        ; the heading, and the lines
  (append (loop for (nil . pieces) in *catalogue* for (nil heading) in *headings* collect (cons heading (mapcar #'second pieces)))
          (list (cons "Outfits" *outfit-names*) (cons "Hair" *hairdos*) (cons "Hair dye" (mapcar #'first *hairs*)) (cons "Skin" (mapcar #'first *skins*)) (cons "Eyes" (mapcar #'first *eyes*))
                (cons "My looks" *looks-lines*) (cons "Occasions" (mapcar #'first *occasions*))
                (cons "Dye pot" (mapcar #'first *dyes*)) (cons "Menu" *menu-lines*) (cons "Go where?" '("Stay here" "Beach" "Cafe" "Bedroom" "Church" "Daytime" "Night" "Rain" "Snow")))))
(defconst +clothes-sections+ (length *headings*))
(defun section-number (heading) (position heading *sections* :key #'car :test #'string=))
(defgbmacro section-of (heading) (section-number heading))

(defmacro define-names ()
  (let ((names (loop for s in *sections* append (cdr s))))
    (dolist (n names) (when (> (length n) 10) (error "~S is longer than 10" n)))
    `(deftexts names ,@names)))
(define-names)
(defmacro define-headings () `(deftexts headings ,@(mapcar #'car *sections*)))
(define-headings)
(defdata section-first u16 (loop with n = 0 for s in *sections* collect n do (incf n (length (cdr s)))))
(defdata section-size u8 (loop for s in *sections* collect (length (cdr s))))
(defmacro define-looks () `(deftexts look-names ,@(mapcar (lambda (l) (string-downcase (symbol-name l))) *looks*) "no look"))
(define-looks)
(defmacro define-wishes () `(deftexts wish-names ,@(loop for o in *occasions* append (mapcar #'first (subseq (nthcdr 6 o) 0 4)))))
(define-wishes)
(defmacro define-set-names () `(deftexts set-names ,@(mapcar #'first *sets*)))
(define-set-names)

(defdata hair-colors (array u16 12 2) (loop for (nil a b) in *hairs* collect (word-of a) collect (word-of b)))
(defdata skin-colors u16 (mapcar (lambda (s) (word-of (second s))) *skins*))
(defdata eye-colors u16 (mapcar (lambda (s) (word-of (second s))) *eyes*))
(defdata hairdo-cloth u8 (list (cloth-number 'hair-long) (cloth-number 'hair-waves) (cloth-number 'hair-half-up) (cloth-number 'hair-bob) (cloth-number 'hair-pixie) (cloth-number 'hair-curls)
                               (cloth-number 'hair-ponytail) (cloth-number 'hair-twin-tails) (cloth-number 'hair-braids) (cloth-number 'hair-bun)))
(defdata hairdo-front u8 (list (sprite-number 'long) (sprite-number 'waves) (sprite-number 'half-up) 255 255 (sprite-number 'curls) (sprite-number 'ponytail) (sprite-number 'twin-tails) (sprite-number 'braids) 255))
(defdata hairdo-behind u8 (list (sprite-number 'back-long) (sprite-number 'back-long) (sprite-number 'back-long) 255 255 (sprite-number 'back-curls) (sprite-number 'back-ponytail) (sprite-number 'twin-tails) (sprite-number 'braids) 255))
(defdata hairdo-tied bool (mapcar (lambda (h) (if (member h '("Half up" "Ponytail" "Twin tails" "Braids" "Bun" "Pixie") :test #'string=) t nil)) *hairdos*))

;;; ---- long texts, in lines of 20 --------------------------------------------------------------------------------------------------------------

(defun wrap (text &optional (width 20))
  (let ((lines nil) (line "") (start 0))
    (loop
      (let* ((end (or (position #\Space text :start start) (length text))) (word (subseq text start end)))
        (cond ((string= line "") (setq line word))
              ((<= (+ (length line) 1 (length word)) width) (setq line (concatenate 'string line " " word)))
              (t (push line lines) (setq line word)))
        (when (> (length line) width) (error "~S is too long a word" line))
        (when (= end (length text)) (return (nreverse (cons line lines))))
        (setq start (1+ end))))))

(defparameter *how-to*
  '("A paper doll, a wardrobe of 171 things, and fourteen people who want her somewhere."
    "LEFT and RIGHT go from heading to heading. UP and DOWN choose, and A puts it on or takes it off."
    "B turns her round. Always look at the back."
    "SELECT opens the dye pot for what she has on. START has the menu."
    "Style is sums: stars for the pieces, more if they agree, less if they argue, and more for a set."
    "Occasions are at the end of the headings. It is all in what they say."))
(defparameter *ending*
  '("Fourteen people, seventy stars. I've got nothing left to teach you."
    "The number isn't the outfit, though. Look at HER, not at the number."
    "Some days you're sick of being seen, and you've still got to go out. For those days you want a thing that's just on your side."
    "And then you put your hands in your pockets, and you look at the door."
    "Go ON, babe. You look amazing."
    "    A."))

(defparameter *paragraphs*                      ; (name . text)
  (append (loop for p in *pieces* for i from 1 collect (cons (list :piece i) (third p)))
          (loop for (name) in *outfits* for i from 0 collect (cons (list :outfit i) name))
          (loop for o in *occasions* for i from 0
                collect (cons (list :title i) (second o)) collect (cons (list :who i) (third o)) collect (cons (list :ask i) (sixth o))
                append (loop for s in (nthcdr 10 o) for j from 0 collect (cons (list :said (+ (* 3 i) j)) s)))
          (loop for p in *how-to* for i from 0 collect (cons (list :how i) p))
          (loop for p in *ending* for i from 0 collect (cons (list :end i) p))))
;; In what somebody says, the last place of a line is for the arrow.
(defparameter *wrapped* (mapcar (lambda (p) (wrap (cdr p) (if (eq (caar p) :said) 19 20))) *paragraphs*))
(defmacro define-lines () `(deftexts lines ,@(apply #'append *wrapped*)))
(define-lines)
(defdata paragraph-line u16 (loop with n = 0 for w in *wrapped* collect n do (incf n (length w))))
(defdata paragraph-size u8 (mapcar #'length *wrapped*))
(defun paragraph (kind &optional (n 0)) (or (position (list kind n) *paragraphs* :key #'car :test #'equal) (error "No text ~S" kind)))
(defgbmacro text-of (kind &optional (n 0)) (paragraph kind n))
(defconst +how-to+ (length *how-to*)) (defconst +ending+ (length *ending*))
;; A title has one line, and the name of a piece three
(loop for ((kind) . text) in *paragraphs* for w in *wrapped* do (when (and (eq kind :title) (cdr w)) (error "~S is too long" text)))
(loop for p in *pieces* for w in *wrapped* do (when (> (length w) 3) (error "The name of ~S has ~D lines" (first p) (length w))))

(defconst +occasions+ (length *occasions*))
(defdata occasion-place u8 (mapcar #'fourth *occasions*))
(defdata occasion-style u8 (mapcar #'fifth *occasions*))
