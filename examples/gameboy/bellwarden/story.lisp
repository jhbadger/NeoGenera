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
    ;; ---- 3: the strand ----
    (intro-3
     (:view strand)
     "The ferryman's other boat leaks. Where the Marl meets the sea, the tide takes it, and puts it down hard on the Salt Strand."
     (tamsin "He knew. That old eel knew about the hole.")
     (:song 5)
     (merle "Get off the sand! Get OFF the sand! The lights are out!")
     "A girl on a gray heron comes down out of the dusk, all elbows."
     (merle "I am Merle. I keep the beacons. Skerry's lot doused them, so the boats run aground, and then they pick the bones.")
     (odo "Wreckers. In my day we hanged them.")
     (merle "There is a barge out there with forty people on it. It will come in on this tide.")
     (wren "How many beacons?")
     (merle "Three. I can fly, but I cannot hold off a dozen hooks and light a fire."))
    (open-3
     (merle "Anybody can light one. Stand on it. My heron hates bows, so keep the bowmen off me.")
     (wren "All three, then, before the tide."))
    (boss-3 (skerry "A lit beacon is money out of my mouth, little bell."))
    (fall-3 (skerry "Go on, then. Burn your... pretty lights..."))
    (turn-3 (soldier "Boots on the sand! Come and see what the sea brought us!"))
    (outro-3
     (:song 4) (:view strand)
     "Three fires stand up along the shore. Out on the dark water, the barge turns, slow as a cow, and goes round the rocks."
     (merle "They will never know. That is the job, really.")
     (wren "It is our job, too.")
     (merle "Those wagons you want went inland. I saw them from above. Kell way. I could show you.")
     (tamsin "And the beacons?")
     (merle "My gran has them. She only let ME do it because of her knees. She bites wreckers."))
    ;; ---- 4: the wood ----
    (intro-4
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
    (open-4
     (wren "The one with white hair, in violet. Do not hurt her. Let me stand beside her and talk."))
    (boss-4 (crail "More firewood! Come here and be counted!"))
    (fall-4 (crail "The trees... were not even... good oak..."))
    (talk-ilka
     (wren "You were singing the evening peal. My master taught me that one.")
     (ilka "It is the only song I know. I am Ilka. I rang the bell at Sarn, until I gave it to the Regent.")
     (wren "You gave it?")
     (ilka "She said that one great bell could end the Hush forever. I had lost a sister. I believed it.")
     (ilka "Then I heard her at night, talking to the mist. And I heard the mist answer.")
     (wren "Come with us. Ring for somebody else.")
     (ilka "...Yes. Yes, I think I will."))
    (outro-4
     (:song 4) (:view wood)
     "The axes stop. One by one, between the trunks, the stags come out to look."
     (thale "They say thank you. They also say that you smell of eels.")
     (tamsin "That is me.")
     (thale "I promised to carry you. I did not promise it would be comfortable."))
    ;; ---- 5: the stockade ----
    (intro-5
     (:view stockade)
     "A day from Kell the road runs through Hob's Cross. There is a fence round it now, and the fence is new."
     (thale "The stags will not go near. They say it smells of people who are waiting.")
     (ilka "It is for the ones who would not give up their bells. Whole villages. I... I had heard that it was only for a week.")
     (:song 5)
     (hobb "Six more loads for the furnace! And you, boy, stand up straight. You guard them, you do not chat with them!")
     (jory "They have not had any water, sir.")
     (hobb "Then they will be quiet, will they not?")
     (odo "I know that lad. That is Jory, the miller's boy. He used to swing on my gate."))
    (open-5
     (odo "Jory will not raise a hand to us. Get me beside him, and let me talk to him.")
     (wren "Hobb is at the north end. Take him, and the rest will run."))
    (boss-5 (hobb "I have a warrant for this! I have a warrant for ALL of this!"))
    (fall-5 (hobb "Somebody will... be writing... a letter..."))
    (turn-5 (soldier "Riders to the side gates! Shut them in!"))
    (talk-jory
     (odo "Jory. Does your mother know what you do here?")
     (jory "She is in here, Odo. Third hut. They put me on the gate so that I would keep quiet about it.")
     (odo "And have you?")
     (jory "...I have been so quiet that I cannot hear myself.")
     (odo "Well then. I have a gate that wants opening, and I am an old man. Give me a hand.")
     (jory "Yes. YES. Hobb! HOBB! I resign!"))
    (outro-5
     (:song 4) (:view stockade)
     "The gates come off their hinges. Four villages walk out, blinking, and somebody starts to sing, badly."
     (wren "Where will they go?")
     (thale "Into the Staghorn, until this is done. The stags are not pleased. They will do it.")
     (ilka "They looked at me. They all knew my voice. I sang while they built this fence.")
     (wren "Then sing for them while they leave it."))
    ;; ---- 6: the foundry ----
    (intro-6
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
    (open-6
     (gudrun "Hold them for seven turns and I shall have it up. They will come by every door.")
     (odo "Two ways into this room, above and below. I will take one. Find me somebody for the other."))
    (boss-6 (dray "I taught you to pour, girl! I will teach you to burn!"))
    (fall-6 (dray "Ah. Let the fire... go out. It has been... so loud..."))
    (turn-6 (soldier "The south door is open! Get in behind them!"))
    (outro-6
     (:song 4) (:view foundry)
     "The floor groans, and the mold comes up on its chains, black and whole."
     (gudrun "There. Whatever she does with the big one, we can cast seven small ones again.")
     (wren "You said that the abbey bell would not melt.")
     (gudrun "So they threw it in the abbey lake. If you want to know why the Regent does all this, ask there. That is where the boy went in.")
     (wren "What boy?")
     (gudrun "Hers."))
    (crossroads
     (:view foundry)
     (thale "Two roads to the abbey. The high one goes over the Cold Stair, where only hounds and hermits live.")
     (ilka "The low one goes through Sarn. My town. It has had no bell since spring. Somebody could still be there.")
     (odo "We cannot do both. The mist will be at the abbey before us as it is.")
     (wren "Then I will choose, and I will be sorry either way."))
    ;; ---- 7: the high road ----
    (intro-7
     (:view pass)
     "The Cold Stair has nine hundred steps, and the wind has been sitting on every one."
     (gudrun "I pour bronze for a living. I am not built for this.")
     (:song 5)
     (yarrow "That is far enough! The Marshal pays me for every track that stops on this stair.")
     "Behind her, in the white, something with a great many legs begins to run."
     (hale "Hounds go for the one who runs. So do not run.")
     "An old man has come out of a hut with a sword as long as a door. He does not seem to be in any hurry."
     (hale "Hale. I taught swords at the palace, until I asked what they were for. Is that Dray's hammer you have there?")
     (gudrun "Dray is dead.")
     (hale "Ah. Then you are the ones to walk with."))
    (open-7
     (hale "The cairn at the top is the end of her country. Get your ringer onto it, and Yarrow will call them off.")
     (wren "Deep snow slows us down. The hounds as well, I hope."))
    (boss-7 (yarrow "Good dogs eat first. That is the only law up here."))
    (fall-7 (yarrow "Down, my dears... down. It is... all right..."))
    (turn-7 (hale "More of them, from behind! Backs together!"))
    (outro-7
     (:song 4) (:view pass)
     "From the cairn one can see the whole vale. There is not much left of it. It is like looking down into a bowl of milk."
     (hale "When I was a boy we could count seven steeples from here.")
     (wren "And now?")
     (hale "Now I shall go down there, and count them from closer by. I have been up here being right for long enough."))
    ;; ---- 8: the low road ----
    (intro-8
     (:view sarn)
     "Sarn stands up to its windows in white. The doors are open. The tables are laid."
     (ilka "That was the baker's. That was my aunt's. That was... I do not know what that was. Oh, I do not KNOW.")
     (:song 5)
     "A bell-less tower. A chapel under it. And behind the chapel door, very faintly, somebody coughs."
     (perrin "(He writes:) People. Alive. Thirty, or more.")
     (cantor "...all together, now... from the beginning... until nobody is left out...")
     (ilka "That is Master Orm. He led the choir. He is leading it still.")
     (gudrun "I can brace the back wall and get them out that way. Seven turns. Do not let one of those things touch the door."))
    (open-8
     (gudrun "If they get to the door, it is over. Nobody else matters to them.")
     (ilka "There is one who does not come with the others. There, in the square. Wren, she stands like my sister. I must talk to her."))
    (boss-8 (cantor "You are flat, child. In the white, nobody is flat."))
    (fall-8 (cantor "Rest... two, three... and rest..."))
    (turn-8 (thale "They come out of the lake! They come out of the WELLS!"))
    (talk-una
     (ilka "Una. Una, it is Ilka. You had the low part. I always had the high one.")
     (una "...low...")
     (ilka "You put salt in Orm's water, and he sang like a goat. You laughed until you were sick on my shoes.")
     (una "...they were... ugly shoes.")
     (ilka "THEY WERE UGLY SHOES!")
     (una "I cannot come all the way back. There is no bell to hold me. But I can walk beside you, I think. If you keep talking."))
    (outro-8
     (:song 4) (:view sarn)
     "The back wall comes down in a cloud of plaster, and thirty-one people of Sarn go up the hill with their coats over their heads."
     (gudrun "That is a good wall. I am sorry about the wall.")
     (ilka "They will need a bell here. A real one. With a low voice.")
     (gudrun "I shall write it down."))
    ;; ---- 9: the abbey ----
    (intro-9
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
    (open-9
     (wren "The mist itself bites. Do not end a turn in it if you can help it.")
     (ilka "Their touch is a song, not a blow. Armor will not help. Perrin and I can bear it best."))
    (boss-9 (abbot "Give me your name, child. You will not miss it."))
    (fall-9 (abbot "Emric. That was it. His name was... tell her I remembered..."))
    (turn-9 (ilka "More of them, in the white! Close up!"))
    (outro-9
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
    (una-9
     (una "I heard that. I heard it with my feet. Ilka, I have FEET.")
     (ilka "You have half a foot. Do not show off."))
    ;; ---- 10: Harrow ----
    (intro-10
     (:song 5) (:view harrow)
     "Between the abbey and the capital lies Harrow, where the wheat is ripe, and there is nobody to cut it but the army."
     (vane "I am Marshal Vane. You will put down that bell, and go home.")
     (wren "There is no home, Marshal. Look behind us.")
     "The mist stands along the hills like a second army. It is not in any hurry, either."
     (vane "The Regent will end that tonight, with one stroke. I have her word.")
     (jory "She gave US her word, sir! She gave it to every village in the stockade!")
     (vane "...I have her word. It is all I have. Sound the advance."))
    (hale-10
     (hale "Vane. You still drop your left shoulder.")
     (vane "Master Hale. I had hoped that you were dead.")
     (hale "I hear that often. Come and let me look at that shoulder."))
    (open-10
     (odo "They will come over both bridges, and through the fords. Let them. It is a narrow river.")
     (merle "There is a tin man on the bridge road. A bell with LEGS. Who makes a bell with legs?")
     (gudrun "Ashlar does. My best pupil. They are slow, and thick, and quite deaf to hammers. Sing to them."))
    (boss-10 (vane "I do not hate you. I should like you to know that."))
    (fall-10 (vane "Tell her that... I held. Tell her... I ought not to have."))
    (turn-10 (soldier "The horse is round! Take them in the wheat!"))
    (outro-10
     (:song 4) (:view harrow)
     "When Vane falls, the drums stop. The soldiers look at each other, and then at the hills behind them, where it is white."
     (jory "Go home! All of you! Take somebody with you! Shout names!")
     "For a while, there is a great noise of names over the wheat."
     (wren "It hears them. Look. The mist has stopped.")
     (perrin "(He writes:) Not for long. But I did not know that it could."))
    ;; ---- 11: the walls ----
    (intro-11
     (:song 5) (:view walls)
     "Night, and the walls of the capital. Every lamp is lit, and there is nobody under them."
     (ashlar "Mistress Gudrun! Have you come to see my children? They never tire, and they never ask what for.")
     (gudrun "I taught you to put a voice in metal, Ashlar. You have put a gag in it.")
     (ashlar "It is what she ordered. Everybody orders quiet, in the end.")
     (wren "The gate behind her. Is it locked?")
     (gudrun "It is a pupil's gate. I will have it open while you say hello. Just get there."))
    (open-11
     (tamsin "Two planks at the sides, one bridge in the middle. Do not all take the same one.")
     (wren "I go for the gate. Keep her children off my back."))
    (boss-11 (ashlar "Careful! That one is not dry yet!"))
    (fall-11 (ashlar "Mistress... is it... a good bell...?"))
    (turn-11 (soldier "Round the moat! Drive them into the water!"))
    (outro-11
     (:view walls)
     (:song 4)
     "The gate opens without a squeak. Gudrun looks at the hinges for a long time."
     (gudrun "She oiled them the way I showed her.")
     "Behind the wall the streets are empty, and swept, and white to the knee."
     (tamsin "The front stairs will be full of guards. There is a drain. There is always a drain. I have sold eels to this palace."))
    ;; ---- 12: the undercroft ----
    (intro-12
     (:song 5) (:view undercroft)
     "Under the palace there is an older one. Four chimes hang in its corners. The ringers of Orrin learned their trade here."
     (perrin "(He writes:) The stair only opens for a full peal. All four. It was a test, for pupils.")
     (echo "It was a test, for pupils.")
     (wren "Who said that?")
     (echo "Who said that? Pull with your legs, child. It likes nobody. It is a bell.")
     (wren "That is Tace. That is... no. That is ME, being Tace.")
     (echo "I am everything that anybody said and nobody listened to. There is such a lot of me. Come and be some more."))
    (open-12
     (ilka "Four chimes, one in each corner. Anybody can strike one.")
     (wren "Split up, then, and stay in twos. And do not answer her."))
    (boss-12 (echo "I would have come home by dusk. You SAID that. You said it to your mother."))
    (fall-12 (echo "...somebody... heard... me..."))
    (turn-12 (soldier "(There is nobody there. Only boots, and a voice that calls out the watch.)"))
    (outro-12
     (:song 4) (:view undercroft)
     "Four notes, and then the four together. Dust runs down the wall in a line, and the line becomes a door."
     (wren "My mother went into the mist when I was six. I was late. I did say that.")
     (odo "I know, lass. I was on the gate.")
     (wren "You never told me.")
     (odo "You never asked who left it open for her, all that night.")
     (wren "...Come on. It is one more stair."))
    ;; ---- 13: the Great Bell ----
    (intro-13
     (:song 5) (:view hall)
     "The top of the stair. No dogs, no doors, no feet in the passages. The Great Bell hangs in its hall like a held breath."
     (coyle "You are the ringer's girl. I took your bell. I am sorry. I would take it again.")
     (wren "Emric went out because a rope broke. He was seven. The Abbot remembered his name.")
     (coyle "Do not. Say it. To me.")
     (wren "If you ring that, he is gone. There is no door in it. The King wants the vale quiet, and we are the last noise.")
     (coyle "I have stood on that shore for eleven years. I will not stand there one night more.")
     (coyle "Guards. Keep them away from the rope."))
    (open-13
     (gudrun "It is a good bell. I am sorry it is such a good bell.")
     (wren "Everyone home, after this. Every one of us. Go."))
    (boss-13 (coyle "What would you have done? Tell me! What would you have done?"))
    (fall-13
     (coyle "He said... that he would give him back...")
     (:song 5)
     (king "I SAID THAT YOU WOULD HEAR HIM. YOU WOULD HAVE. ONCE.")
     (coyle "Emric. His name is Emric. Do you hear me? EMRIC!")
     (king "HOW LOUD YOU ALL ARE. COME, THEN. I WILL BE THE LAST THING THAT YOU HEAR.")
     (:song 7)
     (wren "So that is what a mist looks like when it is afraid. All of you, with me!"))
    (boss-king (king "GIVE ME YOUR NAMES."))
    (fall-king (king "...what... is that... sound..."))
    (outro-13
     (:song 4) (:view hall)
     "Quiet. The ordinary kind, with breathing in it."
     "The King is a little frost on the floor. But the Hush still stands at every window, and there are faces in it."
     (coyle "The rope is there. One pull, and there is no more mist, and nobody will be lost again. Never.")
     (coyle "Or break it, and cast your seven, and ring them every dusk until you die, and call them home, one at a time.")
     (coyle "I cannot choose. I have shown what I choose.")
     (gudrun "I can crack it with one good blow. Or you can ring it. You are the ringer.")
     (wren "..."))
    (help
     (:view camp)
     "Bring your people through each battle. If Wren falls, or the goal is lost, it begins again."
     (odo "A turns a choice into a deed, and B takes it back. START finds who has not moved yet.")
     (tamsin "SELECT on somebody tells you all about them. SELECT on empty ground shows where the other side can strike.")
     (gudrun "Bronze drowns silver. Silver shatters iron. Iron cracks bronze. The better metal hits harder and more often.")
     (wren "Stand side by side. Friends make each other surer, and those who have talked by the fire more still.")
     (merle "What flies goes over anything, but hates a bow. Riders are fast, but not between trees.")
     (perrin "(He writes:) A song goes round armor. Woods, wheat and shrines are good to stand in.")
     (gudrun "In camp I can temper a weapon three times, or cast it again in another metal.")
     (hale "At level 10, everybody finds a calling. One of two. Choose slowly."))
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
    (tale-merle (merle "Merle has nine herons now, and a new beacon, and a very old gran who will not come down from it."))
    (tale-jory (jory "Jory mended the mill. He talks all day long, to everybody, and nobody has ever told him to stop."))
    (tale-una (una "Una came back on the ninth evening, all of her, and asked whose ugly shoes those were."))
    (tale-hale (hale "Hale teaches again. The first lesson is what they are for. Most pupils never need a second."))
    (tale-ilka-ring (ilka "Ilka rings at Sarn again. She sings the high part. She leaves room for the low one."))
    (tale-una-ring (una "Una went out with the last of the bell, like breath on a window. Ilka was holding her hand."))
    ;; ---- the fallen ----
    (last-wren (wren "Not yet... it is almost... dusk..."))
    (last-odo (odo "The gate... is yours now. Mind the hinge."))
    (last-tamsin (tamsin "Well. That was... a bad bargain."))
    (last-perrin (perrin "(The slate is blank. He is smiling.)"))
    (last-thale (thale "Let the stag go home. He knows... the way."))
    (last-ilka (ilka "I can hear her. She has kept... the low part..."))
    (last-gudrun (gudrun "Cast it thick... at the lip..."))
    (last-merle (merle "Let her go... she knows... where the sea is..."))
    (last-jory (jory "I said it out loud, though. Did you... hear me...?"))
    (last-una (una "...high part... Ilka. You always... had the high..."))
    (last-hale (hale "Hm. A little late on... the parry..."))
    ;; ---- by the fire: when two of them become friends ----
    (bond-1 (wren "You should be home by a stove, Odo.") (odo "I had a stove. It never said a word to me in thirty years.") (wren "And I do?") (odo "You talk in your sleep, lass. Bell ropes, mostly. It is good company."))
    (bond-2 (tamsin "Why does a gate need a man, anyway? It is a gate.") (odo "Anybody can shut one. The man is there to open it.") (tamsin "Hm. That is nearly wise.") (odo "I have had a lot of time to think of it."))
    (bond-3 (perrin "(He writes:) What did my voice sound like? I have begun to forget.") (wren "I never heard it, Perrin. We met after.") (perrin "(He writes:) Of course. Yes.") (wren "But I know what it is like. It is slow, and kind, and spells everything right."))
    (bond-4 (merle "Will your eels bite him?") (tamsin "They are smoked, dear.") (merle "Oh. Will HE bite them?") (tamsin "That is the last of my stock. ...Look at that. He bows. Fine. ONE more."))
    (bond-5 (thale "Your bird insulted my stag.") (merle "Your stag stood on his foot!") (thale "He says that it was a small foot.") (merle "...He says that they are friends now. They have both decided that WE are the problem."))
    (bond-6 (ilka "I took voices, Perrin. For her. I sang the ringers to sleep. Perhaps I sang you.") (perrin "(He writes:) You did. I knew the tune when I met you.") (ilka "And you said nothing?") (perrin "(He writes:) That is a joke that I am allowed to make, and you are not.") (ilka "...You are a terrible monk."))
    (bond-7 (ilka "How did you know that I would come, in the wood?") (wren "I did not. I was so frightened that my teeth hurt.") (ilka "You looked so sure!") (wren "It is the hammer. Everybody looks sure with a hammer."))
    (bond-8 (jory "I should have opened that gate on the first day.") (odo "You should.") (jory "You are meant to say that it is all right.") (odo "It is not. But you did open it. I have known men who are still thinking it over."))
    (bond-9 (gudrun "Hold the tongs. Not like that. You hold them like a letter from a girl.") (jory "I have never had a letter from a girl.") (gudrun "I can see that. Here. Hot end AWAY from the mustache you hope to have.") (jory "...Is this a lesson?") (gudrun "It is if you still have hands tomorrow."))
    (bond-10 (thale "A hundred oaks for each bell. Did you count?") (gudrun "No. I counted the bells.") (thale "Count both, next time.") (gudrun "There is a way to do it with charcoal from windfall. It is slower.") (thale "The stags say that slower is a kind of music. I do not always know what they mean."))
    (bond-11 (ilka "Sing the low part.") (una "I cannot remember all of it.") (ilka "Then hum where the holes are.") (una "It is mostly holes, Ilka.") (ilka "So was your singing before. Come on. From the top."))
    (bond-12 (perrin "(He writes:) What is it like, in there?") (una "Like being about to say something.") (perrin "(He writes:) I know that one.") (una "Yes. I heard you. You are very loud, in there. You were saying the names of the whole choir."))
    (bond-13 (hale "Again.") (jory "I have done it forty times!") (hale "And in which of them did you look at my eyes?") (jory "...None?") (hale "Forty-one.") (jory "Your eyes look at my FEET.") (hale "Good. Now we can begin."))
    (bond-14 (hale "You hit like a ringer. All at the end of the swing.") (wren "Is that wrong?") (hale "It is, until it lands. I would not change it. I would only stand somewhere else.") (wren "Is that what you did? For twenty years?") (hale "...You also talk like a ringer."))
    (bond-15 (tamsin "Say what you like about me. You cannot.") (perrin "(He writes a good deal, and turns the slate round.)") (tamsin "...There are two of those words that I do not know.") (perrin "(He writes:) They are compliments.") (tamsin "Then why are you drawing an eel?"))
    (bond-16 (gudrun "Does she ring true? The one from Low Anwick?") (wren "She is a little flat in the rain.") (gudrun "They all are. It is not a fault. It is how you know that it is raining.") (wren "Could you cast her again? Exactly?") (gudrun "No. Nobody can. I can cast her sister."))
    ;; ---- cottages ----
    (visit-1 "An old woman presses a bottle into your hands. \"For the road. And for the bell.\"")
    (visit-2 "The smith's boy shows you how to roll with a blow. Defense goes up by 1.")
    (visit-3 "A retired soldier drills you in the yard till it hurts. Power goes up by 1.")
    (visit-4 "The eel smokers leave you two draughts and a strong smell.")
    (visit-5 "A bow hangs over the hearth, made of river reed and patience. \"Take it. He is not coming back for it.\" It is for Tamsin.")
    (visit-6 "A drowned man's chest, dry inside. There is silver in it for eight ferries.")
    (visit-7 "Bread, still warm, and a long spear behind the door. \"It was my husband's. He stood on the harbor wall with it.\" It is for Odo.")
    (visit-8 "The hermit's hut. He has left the door open, and a lance with thorns down the haft leans by it. \"For the one with the antlers.\" It is for Thale.")
    (visit-9 "Ilka's aunt left her music on the stand. One page of it hums. It is a verse that Ilka never dared to sing.")
    (visit-10 "A child's drawing, under a cup: everybody in Sarn, holding hands. It is hard to be afraid after that. Resistance goes up by 2.")
    (visit-11 "Shelves of small brown bottles, and a cat, which is perfectly well, and wants its supper.")
    (visit-12 "\"For the bell fund\", says the jar. It is full. They had been saving for a bigger one.")
    (visit-13 "The reaper shows you how to step so that the wheat does not hear you. Speed goes up by 2.")
    (visit-14 "The farmer is burying his silver. He looks at the hills, and at the hole, and gives it to you.")
    (visit-15 "Two bottles, and a pie. The pie does not last long enough to be of any use in battle.")
    (visit-16 "The last lamplighter of the capital. He shows you where to hit a thing that is made of metal. Power goes up by 2.")
    (gift-13 (gudrun "Wren. I had a little of the abbey bell left over. I made you this.") "Wren has the Dawn Hammer.")))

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
;; A table can be 16 KB long, so the scripts are in four parts.
(defparameter *part-of* (loop with sum = 0 with all = (reduce #'+ *scripts* :key #'length) for s in *scripts* collect (min 3 (floor (* 4 sum) all)) do (incf sum (length s))))
(defun part (n) (loop for s in *scripts* for p in *part-of* when (= p n) collect s))
(defmacro defpart (name n) `(defdata ,name u8 (append (flat (part ,n)) (loop repeat 140 collect 0))))
(defpart scripts-0 0) (defpart scripts-1 1) (defpart scripts-2 2) (defpart scripts-3 3)
(defdata script-part u8 *part-of*)
(defdata script-at u16 (loop for n below 4 append (running (part n))))
(deftexts face-names . #.(loop for (name) in *faces* collect (string-capitalize (string (if (same name 'king) "Quiet King" name)))))
