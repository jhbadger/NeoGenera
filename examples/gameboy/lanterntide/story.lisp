;;;; story.lisp -- everything that happens on the night of Lantern Tide, and its translation into tables.
;;;;
;;;; A page of the story is (name place who . things).  WHO stands across from Fen, or is NIL.  The things are, in the order they happen:
;;;;   "text"                         what is read, cut into pages of six lines
;;;;   (turn hare)                    Fen becomes something else, before the text that follows
;;;;   (gain sprig)                   something is true from now on, see *FACTS*
;;;;   (-> "a choice" page)           at most five, at the end; after it can come :IF fact and :UNLESS fact
;;;;   (next page)                    no choice: it goes on there
;;;;   (end "Name")                   the end
;;;; The page BACK is the square, at the hour it is by then; after three visits it is the last hour before dawn.

(in-package :gb-user)

(defparameter *facts* '(crumb pencil heard lit sprig rope needle mask at-hedge at-tide at-shop at-tower)
  "SPRIG, ROPE, NEEDLE and MASK are what the four crafts give her; AT-... are the doors she has gone through.")

(defparameter *story*
  '((start workshop nil
     "Every witch on the island of Gullhithe has a lantern, and it burns in the color of her craft."
     "Green for hedge. Blue for tide. Copper for mending. Violet for shape."
     "Fen Tallow comes from nine generations of candle makers. Her lantern is beautifully made. It has never once lit."
     "And tonight is LANTERN TIDE. At dusk the sea goes out. At dawn the lanterns on the wall call it home."
     (-> "Take the lantern to the square" square) (-> "Try once more to light it" spark))
    (spark workshop crumb
     "Fen strikes a match. The wick looks at it the way a cat looks at a bath."
     "\"Wrong end,\" says a teacup. There's a crab in it."
     "\"I'm Crumb. I came in with the driftwood. The sea left in a hurry tonight. Never said when it'd be back. It always says.\""
     (-> "\"Come with me, Crumb.\"" with-crumb) (-> "\"What do you mean, a hurry?\"" crying))
    (crying workshop crumb
     "\"It was crying,\" says Crumb. \"Forty lamps on a wall, all shouting COME HOME. And nobody asks it where it's been.\""
     "Fen puts the teacup in her coat pocket. Crumb doesn't object."
     (gain crumb) (next square))
    (with-crumb workshop crumb
     "\"Is there a biscuit in it?\" There's half a biscuit in it. Fen puts the teacup in her coat pocket, crab and all."
     (gain crumb) (next square))
    (square square ash
     "Mr. Ash, the Registrar, has set up his desk under the clock."
     "\"Tallow, Fen. Craft?\" His pen waits. It has been waiting for three years."
     "\"I'm still looking,\" says Fen."
     "\"The ledger has four columns, Miss Tallow. It hasn't got one for looking. Bring me a lit lantern by dawn, or I'll have to put you in the MARGIN.\""
     (-> "\"I'll find a color.\"" hub-1) (-> "\"What's the margin like?\"" margin))
    (margin square ash
     "Mr. Ash looks left. He looks right."
     "\"Roomy,\" he admits."
     "Then he remembers himself, shuts the ledger, and drops his pencil. When Fen holds it out to him, he says, \"Keep it. One never knows.\""
     (gain pencil) (next hub-1))
    (hub-1 square nil
     "Nine o'clock. Four doors around the square are lit, one for each craft, and there's time to knock on three of them."
     (-> "Hedge: the bog" ruckle) (-> "Tide: the boat" isk) (-> "Mending: the shop" dob) (-> "Shape: the tower" sallow))
    (hub-2 square nil
     "Midnight, by the town clock. The wind smells of sand. There's time for two more doors."
     (-> "Hedge: the bog" ruckle :unless at-hedge) (-> "Tide: the boat" isk :unless at-tide) (-> "Mending: the shop" dob :unless at-shop)
     (-> "Shape: the tower" sallow :unless at-tower) (-> "Go to the wall" wall))
    (hub-3 square nil
     "Three in the morning. Even the pigeons have gone home. One more door, if she's quick."
     (-> "Hedge: the bog" ruckle :unless at-hedge) (-> "Tide: the boat" isk :unless at-tide) (-> "Mending: the shop" dob :unless at-shop)
     (-> "Shape: the tower" sallow :unless at-tower) (-> "Go to the wall" wall))

    ;; ---- hedge
    (ruckle garden ruckle
     (gain at-hedge)
     "Mother Ruckle's garden is mostly bog. She's being reasonable with a cabbage."
     "\"Hedge craft is listening to slow things,\" she says. \"Now. Three bottles. The labels washed off."
     "\"One's for running, one's for sitting, and one's for tea.\""
     (-> "Drink the green one" hare) (-> "Drink the brown one" toad) (-> "Ask the garden which" ask-garden))
    (hare garden ruckle
     "It tastes of clover and bad ideas. Fen's ears go up. And up. The rest of her goes down."
     (turn hare)
     "She's a HARE, all legs and heartbeat, and the whole night has a smell."
     (-> "Run!" run) (-> "Sit still and listen" hare-ears))
    (run meadow nil
     "The hill goes by under her like a drum. She outruns her shadow. She outruns her name, and Mr. Ash's pen."
     "At the top, wild hares are dancing under the moon. There's a gap in the ring, and it's exactly her size."
     (-> "Step into the ring" end-hare) (-> "Remember the lantern" hare-home))
    (end-hare meadow nil
     "She dances till the moon goes down, and the next night, and the next."
     "Mother Ruckle leaves a carrot and a lantern by the gate. In the morning the carrot is always gone."
     "The lantern is always lit. Nobody has been up early enough to say what color."
     (end "Hare on the Hill"))
    (hare-home garden ruckle
     "Halfway down the hill the clover wears off."
     (turn fen)
     "Fen arrives on two feet and her chin."
     "\"Came back, did you?\" says Mother Ruckle. \"That's the hard half of it. Any fool can run.\" She pins a sprig of SEA LAVENDER to Fen's coat."
     (gain sprig) (next back))
    (hare-ears garden ruckle
     "With ears like these she can hear roots drinking. Beyond that, the harbor. No waves."
     "And beyond that, a long way out, something very large is breathing."
     "\"You hear it too,\" says Mother Ruckle, and tucks a sprig of SEA LAVENDER behind one long ear. Fen sneezes."
     (turn fen)
     "She's Fen again. The ear is a disappointment, after the other one."
     (gain sprig) (gain heard) (next back))
    (toad garden ruckle
     "It tastes of the undersides of things. Fen sits down. She goes on sitting down for longer than there's room for."
     (turn toad)
     "She's a TOAD. It's surprisingly restful."
     (-> "Go on sitting" toad-sits) (-> "Croak for help" toad-croaks))
    (toad-sits garden ruckle
     "An hour passes. A snail passes. It begins to rain, and every drop says where it has been. The sea, it says. The sea, the sea."
     "\"That's all the craft there is,\" says Mother Ruckle. \"Sitting there until it talks.\""
     (turn fen)
     "She helps Fen up off the lily pad, and gives her a sprig of SEA LAVENDER."
     (gain sprig) (next back))
    (toad-croaks garden nil
     "Every toad in the bog answers at once. It turns out they've been wanting a chairman."
     (-> "Accept the chair" end-toad) (-> "Decline, politely" toad-declines))
    (end-toad garden nil
     "Minutes are kept. Motions are carried. The bog has never been so well run."
     "Once a year Mr. Ash comes down in his good boots to compare ledgers. He's heard to say that it's the best evening of his year."
     (end "Madam Chairtoad"))
    (toad-declines garden ruckle
     "Fen thanks the committee. The motion to release her passes by nine to one, with a newt abstaining."
     (turn fen)
     "\"Well, you were polite,\" says Mother Ruckle. \"It's not hedge craft. But it's not nothing.\""
     (next back))
    (ask-garden garden ruckle
     "Fen kneels down in the wet and asks. It takes a long while, because plants don't hurry."
     "At last the cabbage leans, very slightly, toward the blue bottle. It's tea. It's very good tea."
     "\"Nobody ever ASKS,\" says Mother Ruckle, and has to look at the sky for a bit. She gives Fen a sprig of SEA LAVENDER."
     (gain sprig)
     (-> "Finish the tea and go" back) (-> "\"And the sea?\"" ask-sea))
    (ask-sea garden ruckle
     "\"I've a root that goes down to the shore,\" says Mother Ruckle. \"Something out there has stopped. Not gone. Stopped."
     "\"Things do, when you tell them to hurry.\""
     (gain heard) (next back))

    ;; ---- tide
    (isk boat isk
     (gain at-tide)
     "Captain Isk's boat is called the MAYBE. It's lying on its side in the mud."
     "\"Tide craft!\" shouts the captain from the high end of the deck. \"It's mostly knots and being wet! What do you want to learn first?\""
     (-> "The knotted rope" knots) (-> "The weather" cloud) (-> "What's in that tide pool" otter))
    (knots boat isk
     "\"Three knots. The first lets out a breeze. The second lets out a gale. NEVER the third.\""
     "Everyone who has ever held that rope has wondered about the third."
     (-> "Untie the first" breeze) (-> "Untie the third" wyrm))
    (breeze boat isk
     "A small wind gets out. It turns around twice, like a dog, and lies down on Fen's shoulder."
     "\"Ha! It likes you,\" says the captain. \"You'd better keep the ROPE, then. It'll only sulk.\""
     (gain rope) (next back))
    (wyrm boat isk
     "The third knot isn't a wind. It's a door, and the deep sea is on the other side. Salt comes up through Fen's boots. Her spine gets ideas."
     (turn wyrm)
     "She goes up the mast in coils: a SEA WYRM, silver-green, forty feet long, and astonished."
     (-> "Make for deep water" end-wyrm) (-> "Hold on to herself" wyrm-holds))
    (end-wyrm underwater nil
     "She goes out over the sand on the last of the wave, to where the maps stop."
     "Captain Isk adds a small curl to the corner of her best chart. Beside it, in her neatest hand, she writes:"
     "HERE BE FEN. SAY HELLO."
     (end "Here Be Fen"))
    (wyrm-holds boat isk
     "There's a great deal of herself to hold. So Fen ties it in a knot, the only one she knows, the one for candle wicks."
     (turn fen)
     "Loop by loop the sea goes back into the rope, and there's just Fen, with an end in each hand."
     "Captain Isk takes off her hat. \"Nobody has ever tied it up AGAIN,\" she says. \"That's your ROPE now.\""
     (gain rope) (next back))
    (cloud boat isk
     "\"Weather's only water that's changed its mind,\" says the captain, and blows a long note on her pipe."
     "Fen feels light in the head. Then light in the boots. Then light all over."
     (turn cloud)
     "She's a CLOUD. A small one, with opinions."
     (-> "Rain on Mr. Ash" rain) (-> "Look for the sea" cloud-looks) (-> "Drift off with the others" end-cloud))
    (rain square ash
     "Mr. Ash puts up his umbrella without looking up."
     "\"Miss Tallow,\" he says to the sky, \"that is still not a column.\""
     "It was worth it. But it's all the rain she had."
     (turn fen)
     "Fen lands in the fountain."
     (next back))
    (cloud-looks sky nil
     "From up here the sand goes on and on. Far out, where the chart turns black, something glows like a lamp under a blanket."
     "It's the sea. It has curled up around itself, very small."
     "Fen rains herself down over the Maybe with great care, and doesn't miss."
     (turn fen)
     "\"You LOOKED,\" says Captain Isk. \"Most clouds never look. Here. Have the ROPE.\""
     (gain rope) (gain heard) (next back))
    (end-cloud sky nil
     "There's good company in the upper air, and nobody in it has ever been asked for a craft."
     "On washing days the island looks up. \"That's our Fen,\" they say."
     "She always waits until the sheets are in."
     (end "Scattered Showers"))
    (otter boat isk
     "The pool is deeper than it has any right to be. Fen leans over to look. She leans, and the leaning goes on."
     (turn otter)
     "She comes up whiskers first. She's an OTTER. There's a stone in her pocket. Otters have POCKETS!"
     (-> "Swim down" otter-dives) (-> "Juggle the stone" otter-juggles))
    (otter-dives underwater nil
     "Down where it's dark, a lost bit of sea is going around and around the pool, looking for the rest of itself. It's about as big as a puppy."
     (-> "Swim along with it" otter-leads) (-> "Stay here and play" end-otter))
    (end-otter underwater nil
     "They play until the pool forgets that it was lonely."
     "By spring there's a small private sea in one corner of the harbor. It keeps its own hours. It has one otter in it."
     "Visitors should bring a stone. She likes the flat ones."
     (end "The Pocket Sea"))
    (otter-leads boat isk
     "It doesn't want to be shown the way. It wants somebody to come with it."
     "So Fen goes with it, up a thread of salt water, all the way to the toes of the captain's boots."
     (turn fen)
     "\"Huh,\" says Captain Isk. \"THAT'S the craft. You don't call the tide. You keep it company.\" And she gives Fen the ROPE."
     (gain rope) (gain heard) (next back))
    (otter-juggles boat isk
     "She's brilliant at it. Somebody should have told her sooner how brilliant she'd be."
     "Captain Isk applauds. Fen bows, and the stone lands on her nose."
     (turn fen)
     "\"You didn't learn a thing,\" says the captain warmly, and wrings out her hat for her."
     (next back))

    ;; ---- mending
    (dob shop dob
     (gain at-shop)
     "The mending shop belongs to a tin gull named Dob. The old mender made him, and then she retired, and he didn't."
     "\"Mending,\" says Dob, \"is finding out what a thing was for, and forgiving it."
     "\"The town clock's stuck, the teapot's haunted, and I've lost my good needle. Pick one.\""
     (-> "Climb into the clock" clock) (-> "See to the teapot" teapot) (-> "Look for the needle" needle))
    (clock clock nil
     "Inside, the clock is all teeth. One wheel has stopped. There's a nest in it, and in the nest there's a mouse with a very small broom."
     (-> "Build the mouse a ledge" ledge) (-> "Stop the clock and think" stopped))
    (ledge clock dob
     "It takes a cigar box and two hinges. The mouse inspects it, sweeps it, and moves in. The wheel turns."
     "BONG, says the clock, with enormous relief."
     "\"You mended it for both of them,\" says Dob. \"Most people pick one. Take my spare NEEDLE.\""
     (gain needle) (next back))
    (stopped clock nil
     "Fen puts a hand on the pendulum. It stops. So does the smoke above the chimneys. So does Mr. Ash, in the middle of a sneeze."
     "It's two in the morning. It could go on being two in the morning."
     (-> "Leave it stopped" end-clock) (-> "Let go" let-go))
    (end-clock square nil
     "No dawn, then, and no ledger. Fen walks around in the held breath of the island, straightening people's hats."
     "After what might be a year she notices that she's humming, so as to hear something."
     "She can start it again whenever she likes. She's going to. In a minute."
     (end "Two A.M., Forever"))
    (let-go clock dob
     "She counts to three and lets go. The night starts up again with a lurch."
     "\"...CHOO,\" says Mr. Ash, far below."
     "\"Anyone can stop a thing,\" says Dob. \"Starting it again takes a mender.\" He gives her his spare NEEDLE."
     (gain needle) (next back))
    (teapot shop dob
     "\"It's haunted by good manners,\" says Dob. \"Be polite.\""
     "\"How do you do?\" says Fen. AFTER YOU, says the teapot. There's a great deal of steam."
     (turn teapot)
     "Fen's a TEAPOT. She has a lid. It's very hard to think with a lid."
     (-> "Pour" pour) (-> "\"I'm not done brewing.\"" brewing))
    (pour shop dob
     "Out comes every cup of tea she was ever handed by somebody asking what she meant to do with her life. It takes a while."
     (turn fen)
     "When it's all gone she's Fen, and she feels better than she has in weeks. The other teapot has stopped rattling, too."
     "\"That's both of you mended,\" says Dob, and hands her a NEEDLE."
     (gain needle) (next back))
    (brewing shop dob
     "This is said with such dignity that the shelf makes room for her."
     "It's a nice shelf. It has a view."
     (-> "Stay a while" end-teapot) (-> "\"Let me out, please.\"" please))
    (end-teapot shop dob
     "There's a teapot in the window of the mending shop, marked NOT FOR SALE."
     "People come in and tell it their troubles. It has never told anybody what to do. They go away warm."
     "On the night of Lantern Tide, a light shines out of the spout."
     (end "Still Steeping"))
    (please shop dob
     "PLEASE is the right word. It very often is."
     (turn fen)
     "Fen climbs down from the shelf. There's a tea leaf in her hair. She decides to keep it."
     (next back))
    (needle shop dob
     "It isn't under the bench. It isn't in the jar marked NOT NEEDLES."
     "So Fen stops looking for a needle, and looks for something that needs one."
     (-> "Dob's left wing" wing) (-> "The jar marked DO NOT OPEN" jar))
    (wing shop dob
     "Under a loose feather there's a torn seam, and the needle's still in it, halfway along."
     "He'd been mending himself. Somebody came in, and he never got back to it."
     "Fen finishes the row. Dob folds the wing, and unfolds it, and folds it."
     "\"Keep the NEEDLE,\" he says. \"Then I'll know where it is.\""
     (gain needle) (next back))
    (jar shop dob
     "It's full of dark. The dark says thank you, and goes out by the window."
     "\"That was last Tuesday night,\" says Dob. \"I was saving it.\""
     (next back))

    ;; ---- shape
    (sallow tower sallow
     (gain at-tower)
     "Sallow keeps the old lighthouse. Tonight Sallow is a fox in a good coat. They've been so many things that they've forgotten which came first."
     "\"A shape is a question,\" says Sallow, \"and you ask it with your whole body. Choose a mask.\""
     (-> "The owl" owl) (-> "The moth" moth) (-> "The cat" cat) (-> "\"Which one is really you?\"" which))
    (owl roofs nil
     "The mask is light as breath. Fen leans out of the window to see better, and then she's a good way past the window."
     (turn owl)
     "She's an OWL. The dark goes clear as water, with the whole island pinned out under her."
     (-> "Fly along the wall" owl-wall) (-> "Fly out over the sand" owl-sand))
    (owl-wall seawall nil
     "Forty lanterns, four colors. But where the light of two of them overlaps, there's another color. And another."
     "Nobody has given those ones a name. You'd have to be up here to know."
     "She takes the long way back to the tower, thinking."
     (turn fen)
     "\"Keep the MASK,\" says Sallow. \"You asked it a good question.\""
     (gain mask) (next back))
    (owl-sand seabed nil
     "The wind smells of old storms. The tower's a long way behind her, and there's another island ahead."
     (-> "Fly on" end-owl) (-> "Turn back" owl-back))
    (end-owl sky nil
     "She crosses nine islands. On every one there's a wall, and a ledger, and somebody on a roof with a lantern that won't light."
     "Fen calls to each of them. WHO? she says. WHO?"
     "It's a real question. There's plenty of time to answer it."
     (end "Owl of Nine Isles"))
    (owl-back seabed nil
     "As she turns, she sees it: a glow, down in the deepest sand. It swells and fades. It's breathing."
     "She carries that back to the tower as carefully as an egg."
     (turn fen)
     "\"Ah,\" says Sallow. \"Then you'd better keep the MASK. You'll be going out there.\""
     (gain mask) (gain heard) (next back))
    (moth tower sallow
     "The mask is soft. That's the first thing she knows. The second thing is LIGHT."
     (turn moth)
     "She's a MOTH, and every lantern on the wall is the most important thing in the world."
     (-> "Go to the brightest" moth-bright) (-> "Go to the dark one" moth-dark))
    (moth-bright square ash
     "Blue! No, green. No, copper! Violet! Blue! Fen goes around and around until she falls into an inkwell."
     (turn fen)
     "Mr. Ash fishes her out with his pen. She's a good deal bigger by the end of it, and so is the blot."
     "\"Quite,\" says Mr. Ash, not unkindly."
     (next back))
    (moth-dark workshop nil
     "One lantern is dark. It's her own. But a moth's eyes are not a witch's eyes, and Fen, on the glass, holds very still."
     "It isn't dark at all. It's burning. It's burning in a color that people can't see."
     (gain lit)
     (-> "Settle beside the flame" end-moth) (-> "Fly back and tell someone" moth-tells))
    (end-moth workshop nil
     "It's warm there, and it doesn't burn."
     "In the morning her aunt finds a moth asleep in the lantern. She looks at it for some time. Then she hangs it on the wall with the others, and says nothing to anybody."
     "Ships have steered by it ever since. They couldn't tell you why."
     (end "The Lantern Moth"))
    (moth-tells tower sallow
     "Sallow catches her between two paws, in the middle of a word."
     (turn fen)
     "\"--LIT! It's lit! It's always BEEN lit!\""
     "\"Well, of course it has,\" says Sallow. \"Did somebody tell you it wasn't?\" They let her keep the MASK."
     (gain mask) (next back))
    (cat roofs nil
     "It's the least trouble any magic has ever been."
     (turn cat)
     "She's a CAT. Fen has a feeling that she always was, a bit."
     (-> "Go and sit on the ledger" cat-ledger) (-> "Find a warm chimney" cat-chimney))
    (cat-ledger square nil
     "Mr. Ash has gone for a bun. Fen sits down on the ledger, as is required of her, and it falls open at the oldest page."
     "There are no columns on it. There are only names, and one line of brown ink:"
     "THE TIDE COMES TO THOSE WHO GO TO MEET IT."
     (turn fen)
     "She climbs off the desk before anybody sees. She still has the MASK."
     (gain mask) (gain heard) (next back))
    (cat-chimney roofs nil
     "The baker's is the best one. There's a saucer. There are five houses on this street that believe she lives there."
     (-> "Live there" end-cat) (-> "Get up again" cat-up))
    (end-cat roofs nil
     "Fen has five names, five dinners, and no craft whatever. Nobody asks a cat what it does."
     "At Lantern Tide she sits on the wall between the lamps. Sometimes her eyes shine green, and sometimes blue, or copper, or violet."
     "That's her own business."
     (end "Five Dinners"))
    (cat-up tower sallow
     "It takes her nine tries to get up."
     (turn fen)
     "\"Nine is about right,\" says Sallow. \"Leaving a thing you like is most of the craft. Keep the MASK.\""
     (gain mask) (next back))
    (which tower sallow
     "Sallow doesn't answer for so long that they go through three sorts of ears."
     "\"I used to worry about that,\" they say. \"Then one night I thought: who's doing the worrying?"
     "\"That one. Whoever's asking. That one was there every time.\""
     "They give her a MASK. It's blank. \"For later,\" says Sallow."
     (gain mask) (next back))

    ;; ---- the last hour
    (wall seawall ash
     "The stars are going out. On the wall forty lanterns are calling the sea, and the sea isn't coming."
     "\"It has never been late,\" says Mr. Ash. He's holding the ledger the way you'd hold a life belt."
     (-> "Walk out and find it" out) (-> "Hold up a lantern and call" call) (-> "Correct the ledger" ledger :if pencil) (-> "Go home" end-candles))
    (end-candles workshop nil
     "Fen goes home and makes a candle, because that's what her hands do when she's sad. It's a good candle. She makes another."
     "By breakfast there's one for every house on the island. The sea comes in at noon, late and sheepish."
     "Nobody asks what her craft is after that. They're all up too late, reading."
     (end "The Candle Maker"))
    (call seawall ash
     "Fen climbs up on the wall and lifts her dark lantern. What did the night teach her?"
     (-> "Green, for hedge" end-hedge :if sprig) (-> "Blue, for tide" end-tide :if rope) (-> "Copper, for mending" end-mending :if needle)
     (-> "Violet, for shape" end-shape :if mask) (-> "Just shout" shout))
    (end-hedge dawn ruckle
     "The wick takes, green as a new leaf. All along the beach the sea lavender opens, and the tide comes in to it like a cow to clover."
     "Mr. Ash writes her in the first column. She has the plot next to Mother Ruckle's now, and a cabbage of her own."
     "It's a good craft. Some nights the toads ask after her."
     (end "The Hedge Witch"))
    (end-tide dawn isk
     "The wick takes, blue as deep water. The small wind on her shoulder whistles, and far out, the sea lifts its head."
     "Mr. Ash writes her in the second column. She sails on the Maybe now."
     "It's mostly knots and being wet. She has never been so happy, or so wet."
     (end "The Tide Witch"))
    (end-mending dawn dob
     "The wick takes, bright as a new penny. Fen finds the place where the sea has come away from the shore, and she sews it up, with foam for thread."
     "Mr. Ash writes her in the third column. The sign on the shop says DOB AND TALLOW."
     "If you look closely at the tide line, you can still see the stitches."
     (end "The Mending Witch"))
    (end-shape dawn sallow
     "The wick takes, violet as evening. Fen puts on her own face, as if for the first time, and the sea knows it and comes."
     "Mr. Ash writes her in the fourth column. There's a light in the old lighthouse again, and two people to keep it."
     "Visitors are asked not to guess which of them is the fox."
     (end "The Shape Witch"))
    (shout seawall ash
     "Fen shouts. It's a good shout. But everybody has been shouting, all night long."
     "Out on the sand nothing moves. Perhaps the sea has had enough of being shouted at."
     (next out))
    (ledger seawall ash
     "Fen takes the book out of his hands, and Mr. Ash is too surprised to stop her. Four columns, nine generations."
     "She turns it sideways, and with his own pencil she rules a fifth. What should it say at the top?"
     (-> "LOOKING" end-ledger) (-> "Leave it blank" blank))
    (end-ledger dawn ash
     "Mr. Ash reads it. He takes off his glasses and wipes them. \"May I?\" he says."
     "Under her name, very small, he writes his own."
     "By sunrise there's a line all the way around the square. The sea comes in to see what the fuss is about."
     (end "The New Column"))
    (blank seawall ash
     "It's the best-looking column in the book."
     "\"And... the sea?\" says Mr. Ash, in a small voice."
     "Oh. Yes. The sea."
     (next out))

    ;; ---- out on the sand
    (out seabed nil
     "Fen walks out across the floor of the sea with a dark lantern. There are ribs of old ships out here, and one boot, and a great deal of quiet."
     "Behind her the wall gets small."
     (-> "Follow the breathing" deep :if heard) (-> "Ask Crumb the way" crumb-leads :if crumb) (-> "Pick a direction" end-lost))
    (crumb-leads seabed crumb
     "\"Left at the anchor,\" says her pocket. \"Down past the bell. You've got to go sideways a bit. Everybody forgets to go sideways.\""
     (next deep))
    (end-lost dawn nil
     "She walks until the sand looks the same every way. Then the sky turns gray, and along the bottom of it there's a line of white."
     "The sea goes by her on its way home, quite politely, and sets her down on the beach."
     "There's a shell in her pocket. She holds it to her ear. NEXT YEAR, it says, LISTEN FIRST."
     (end "Late, and Wet"))
    (deep deep tide
     "In the deepest place there's a light, and curled around it, nose to tail, lies the TIDE. It's younger than she expected."
     "\"They all want me to come home,\" it says. \"Green says this way. Blue says that way. They want to know which I AM.\""
     "\"And I don't KNOW.\""
     (-> "\"Home is that way.\"" end-obedient) (-> "Sit down next to it" sit))
    (end-obedient dawn nil
     "The Tide sighs, and gets up, and goes where it's told. It doesn't look back."
     "The sea is in by dawn, exactly on time, and every day after that, flat as a plate. The harbor is delighted."
     "Some evenings Fen stands on the wall and tries to remember. Didn't it use to dance?"
     (end "An Obedient Sea"))
    (sit deep tide
     "Fen puts her lantern down on the sand between them. \"Mine doesn't light,\" she says."
     "The Tide puts its nose to the glass. \"What are YOU, then?\" it asks. It really wants to know."
     (-> "\"All of it. Look.\"" patchling :if all-three) (-> "\"It's lit. Look closer.\"" end-between :if lit) (-> "\"I don't know yet.\"" end-company))
    (end-company dawn tide
     "\"Oh, GOOD,\" says the Tide. \"Me neither.\""
     "They sit there until the sky turns pink. Then the Tide gets up, and so does Fen, and they walk in together, not very fast."
     "\"By what craft did you fetch it?\" asks Mr. Ash. \"I kept it company,\" says Fen."
     "He opens his mouth. He closes it. He writes it in the margin. There's plenty of room."
     (end "Company"))
    (end-between dawn tide
     "She tells it what the moth saw. The Tide looks, and goes on looking. \"But that's MY color,\" it says."
     "It follows the lantern home like a calf."
     "Ask anybody on Gullhithe what color the light was, and they'll tell you they couldn't see one. But every night the fish come up to look."
     (end "A Color Between"))
    (patchling deep tide
     "Fen takes out everything the night has given her and lays it on the sand. She looks at it for a while. Then she doesn't choose."
     "She puts it ALL on."
     (turn patchling)
     "Hare's ears, owl's wings, an otter's tail. She's a PATCHLING, sewn together with lantern light, and every stitch of her is Fen."
     "The Tide laughs. When it laughs, there are waves."
     (-> "\"Race you home!\"" end-unsorted))
    (end-unsorted dawn ash
     "They come in over the sand together, roaring, and every lantern on the wall burns every color at once."
     "And Fen's lights. It isn't green, or blue, or copper, or violet. All of them are in it."
     (turn fen)
     "\"But which COLUMN?\" whispers Mr. Ash. Fen thinks about it. There's still a feather in her hair."
     "\"Yes,\" she says."
     (end "Fen, Unsorted"))))

;;; ---- reading the list ---------------------------------------------------------------------------------------------------------------------------

(defconst +back+ 254)
(defun same (a b) (string= (string a) (string b)))
(defun page-number (name) (if (same name 'back) 254 (or (position name *story* :key #'car :test #'same) (error "There is no page ~S" name))))
(defun things (page kind) (remove-if-not (lambda (x) (and (consp x) (same (car x) kind))) (cdddr page)))
(defun fact-mask (name)
  "A bit; ALL-THREE is the highest, which the game sets when she has three of the gifts."
  (cond ((null name) 0) ((same name 'all-three) #x8000) (t (ash 1 (or (position name *facts* :test #'same) (error "There is no fact ~S" name))))))
(defun shape (name) (let ((n (figure name))) (assert (< n 11)) n))
(defparameter *endings* (loop for page in *story* for e = (car (things page 'end)) when e collect (list (car page) (second e))))
(defconst +endings+ (length *endings*))
(dolist (e *endings*) (assert (<= (length (second e)) 17)))  ; that is the room in the album

(defun wrapped (text width)
  "TEXT as lines of at most WIDTH letters."
  (let ((lines nil) (line ""))
    (loop with start = 0
          for end = (position #\Space text :start start) for word = (subseq text start end)
          do (when (> (length word) width) (error "~S is too long" word))
             (cond ((string= line "") (setq line word))
                   ((<= (+ (length line) 1 (length word)) width) (setq line (concatenate 'string line " " word)))
                   (t (push line lines) (setq line word)))
          while end do (setq start (1+ end)))
    (nreverse (cons line lines))))

;; All words are in one long row, each piece ended by 0 and its lines by 10; PIECE-START says where, 16 KB to a table.
(defparameter *pieces* nil) (defparameter *piece-count* 0)
(defun add-piece (lines)
  (push (append (loop for (l . rest) on lines append (map 'list #'char-code l) when rest collect 10) (list 0)) *pieces*)
  (1- (incf *piece-count*)))
(defun cut (text) "The pages of a text: how many pieces." (let ((lines (wrapped text 18))) (loop while lines do (add-piece (loop repeat 6 while lines collect (pop lines))) count t)))

(defparameter *page-table*
  ;; for each page: place, who, the first piece, how many, the piece before which she changes and into what, what is gained, the first choice and how many, what is next, the ending
  (let ((choice 0))
    (loop for page in *story*
          collect (destructuring-bind (name place who . rest) page
                    (let ((first *piece-count*) (count 0) (turn-at 255) (turn-to 255) (gain 0) (first-choice choice))
                      (dolist (x rest)
                        (cond ((stringp x) (incf count (cut x)))
                              ((same (car x) 'turn) (assert (= turn-to 255)) (setq turn-at count turn-to (shape (second x))))
                              ((same (car x) 'gain) (setq gain (logior gain (fact-mask (second x)))))
                              ((same (car x) '->) (incf choice))
                              ((not (member (car x) '(next end) :test #'same)) (error "What is ~S in ~S?" x name))))
                      (assert (<= (- choice first-choice) 5))
                      (assert (= 1 (count-if-not #'null (list (things page '->) (things page 'next) (things page 'end)))))
                      (list (scene place) (if who (figure who) 255) first count turn-at turn-to gain first-choice (- choice first-choice)
                            (if (things page 'next) (page-number (second (car (things page 'next)))) 255)
                            (if (things page 'end) (position name *endings* :key #'car) 255)))))))
(defparameter *choice-table*                    ; the piece, how many lines, the page it goes to, the fact it needs and the one that forbids it
  (loop for page in *story*
        append (loop for (nil text to . keys) in (things page '->)
                     collect (let ((lines (wrapped text 18)))
                               (assert (<= (length lines) 2))
                               (list (add-piece lines) (length lines) (page-number to) (fact-mask (getf keys :if)) (fact-mask (getf keys :unless)))))))

;; Nobody may be lost: every page is reached from the first, and from every page there is an end.
(let ((ways (loop for page in *story* for n from 0
                  collect (cons n (loop for x in (append (things page '->) (things page 'next)) for to = (if (same (car x) 'next) (second x) (third x))
                                        append (if (same to 'back) (mapcar #'page-number '(hub-2 hub-3 wall)) (list (page-number to))))))))
  (let ((reached (list 0)))
    (loop for new = (loop for n in reached append (remove-if (lambda (to) (member to reached)) (cdr (assoc n ways)))) while new do (setq reached (remove-duplicates (append new reached))))
    (loop for page in *story* for n from 0 do (unless (member n reached) (error "Nothing leads to ~S" (car page)))))
  (let ((good (loop for (n . to) in ways unless to collect n)))
    (loop for new = (loop for (n . to) in ways when (and (not (member n good)) (intersection to good)) collect n) while new do (setq good (append new good)))
    (loop for page in *story* for n from 0 do (unless (member n good) (error "There is no end after ~S" (car page))))))

;;; ---- tables ------------------------------------------------------------------------------------------------------------------------------------

(defconst +pages+ (length *story*))
(defmacro defcolumn (name type table n) `(defdata ,name ,type (mapcar (lambda (row) (nth ,n row)) ,table)))
(defcolumn page-place u8 *page-table* 0) (defcolumn page-who u8 *page-table* 1) (defcolumn page-first u16 *page-table* 2) (defcolumn page-count u8 *page-table* 3)
(defcolumn page-turn-at u8 *page-table* 4) (defcolumn page-turn-to u8 *page-table* 5) (defcolumn page-gain u16 *page-table* 6)
(defcolumn page-choice u8 *page-table* 7) (defcolumn page-choices u8 *page-table* 8) (defcolumn page-next u8 *page-table* 9) (defcolumn page-end u8 *page-table* 10)
(defcolumn choice-piece u16 *choice-table* 0) (defcolumn choice-lines u8 *choice-table* 1) (defcolumn choice-to u8 *choice-table* 2)
(defcolumn choice-if u16 *choice-table* 3) (defcolumn choice-unless u16 *choice-table* 4)

(defparameter *word-tables*
  (let ((tables (list nil nil nil)) (starts nil) (which nil) (n 0) (at 0))
    (dolist (piece (reverse *pieces*))
      (when (> (+ at (length piece)) 16000) (incf n) (setq at 0) (assert (< n 3)))
      (push at starts) (push n which) (push piece (nth n tables)) (incf at (length piece)))
    (list (mapcar (lambda (pieces) (or (apply #'append (reverse pieces)) (list 0))) tables) (nreverse starts) (nreverse which))))
(defdata words-0 u8 (first (first *word-tables*))) (defdata words-1 u8 (second (first *word-tables*))) (defdata words-2 u8 (third (first *word-tables*)))
(defdata piece-start u16 (second *word-tables*)) (defdata piece-table u8 (third *word-tables*))

(eval `(deftexts ending-names ,@(mapcar #'second *endings*)))
(deftexts shape-names "FEN" "HARE" "TOAD" "TEAPOT" "OWL" "MOTH" "OTTER" "CAT" "CLOUD" "SEA WYRM" "PATCHLING")
