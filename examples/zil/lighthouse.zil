"The Lighthouse -- a short game for the NeoGenera ZIL Tool Kit.

The keeper is ill and a storm is coming: light the great lamp before the ship
on the horizon runs onto the rocks.  It is written in ZIL with the ZILF library
(zillib), which the Tool Kit has built in."

<VERSION XZIP>
<CONSTANT RELEASEID 1>
<SETG USE-SCORING? T>
<INSERT-FILE "parser">

<CONSTANT GAME-BANNER
"The Lighthouse|
A short evening's work in ZIL">

<CONSTANT MAX-SCORE 30>

<GLOBAL STORM-TURNS 0>
<GLOBAL LAMP-LIT <>>

;"---- the cottage --------------------------------------------------------"

<ROOM COTTAGE
    (IN ROOMS)
    (DESC "Keeper's Cottage")
    (FLAGS LIGHTBIT)
    (OUT TO YARD)
    (EAST TO YARD)
    (ACTION COTTAGE-F)>

<ROUTINE COTTAGE-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "A low room smelling of tar and woodsmoke. The keeper sleeps
fitfully by the stove, wrapped in blankets. A battered dresser stands against
the wall. The door east opens onto the yard." CR>)>>

<OBJECT KEEPER
    (IN COTTAGE)
    (DESC "keeper")
    (SYNONYM KEEPER MAN)
    (ADJECTIVE OLD SLEEPING)
    (FLAGS PERSONBIT NDESCBIT)
    (ACTION KEEPER-F)>

<ROUTINE KEEPER-F ()
    <COND (<VERB? EXAMINE>
           <TELL "Feverish and asleep. The lamp is your job tonight." CR>)
          (<VERB? WAKE TELL TELL-ABOUT>
           <TELL "He mumbles \"Oil... and a match... top of the stair...\" and sleeps again." CR>)>>

<OBJECT DRESSER
    (IN COTTAGE)
    (DESC "dresser")
    (SYNONYM DRESSER DRAWER)
    (ADJECTIVE BATTERED)
    (FLAGS CONTBIT OPENABLEBIT NDESCBIT)
    (CAPACITY 10)>

<OBJECT MATCHBOX
    (IN DRESSER)
    (DESC "box of matches")
    (SYNONYM MATCHES MATCH BOX MATCHBOX)
    (FLAGS TAKEBIT)
    (ACTION MATCHBOX-F)>

<ROUTINE MATCHBOX-F ()
    <COND (<AND <VERB? TAKE> <NOT <FSET? ,MATCHBOX ,TOUCHBIT>>>
           <SETG SCORE <+ ,SCORE 5>>
           <RFALSE>)>>

;"---- outside -----------------------------------------------------------"

<ROOM YARD
    (IN ROOMS)
    (DESC "Windswept Yard")
    (FLAGS LIGHTBIT)
    (WEST TO COTTAGE)
    (IN TO COTTAGE)
    (NORTH TO SHED)
    (EAST TO TOWER-BASE)
    (GLOBAL SHIP)
    (ACTION YARD-F)>

<ROUTINE YARD-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "Grass flattened by the wind runs to the cliff edge. The
cottage is west, a tarred shed north, and the white tower of the lighthouse
rises to the east." CR>
           <COND (,LAMP-LIT
                  <TELL "High above, the great lamp turns, sweeping the sea." CR>)
                 (ELSE
                  <TELL "Far out on the grey water, a ship's lights are moving
toward the rocks." CR>)>)>>

<OBJECT SHIP
    (IN LOCAL-GLOBALS)
    (DESC "ship")
    (SYNONYM SHIP LIGHTS VESSEL)
    (ACTION SHIP-F)>

<ROUTINE SHIP-F ()
    <COND (<VERB? EXAMINE>
           <COND (,LAMP-LIT <TELL "The ship has turned away, out to sea." CR>)
                 (ELSE <TELL "Too far to hail, and too close to the rocks." CR>)>)>>

<ROOM SHED
    (IN ROOMS)
    (DESC "Oil Shed")
    (FLAGS LIGHTBIT)
    (SOUTH TO YARD)
    (OUT TO YARD)
    (ACTION SHED-F)>

<ROUTINE SHED-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "Barrels, rope and the sharp smell of paraffin. The only way
out is south." CR>)>>

<OBJECT OILCAN
    (IN SHED)
    (DESC "oil can")
    (SYNONYM CAN OILCAN OIL PARAFFIN)
    (ADJECTIVE OIL HEAVY)
    (FLAGS TAKEBIT VOWELBIT)
    (ACTION OILCAN-F)>

<ROUTINE OILCAN-F ()
    <COND (<AND <VERB? TAKE> <NOT <FSET? ,OILCAN ,TOUCHBIT>>>
           <SETG SCORE <+ ,SCORE 5>>
           <RFALSE>)>>

;"---- the tower ---------------------------------------------------------"

<ROOM TOWER-BASE
    (IN ROOMS)
    (DESC "Foot of the Tower")
    (FLAGS LIGHTBIT)
    (WEST TO YARD)
    (OUT TO YARD)
    (UP TO LAMP-ROOM IF OILCAN-CARRIED ELSE "The stair is steep, and you would only have to come back down for the oil.")
    (ACTION TOWER-BASE-F)>

<GLOBAL OILCAN-CARRIED <>>

<ROUTINE TOWER-BASE-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "An iron stair spirals up into the dark of the tower. The
yard is west." CR>)
          (<=? .RARG ,M-BEG>
           <SETG OILCAN-CARRIED <IN? ,OILCAN ,WINNER>>
           <RFALSE>)>>

<ROOM LAMP-ROOM
    (IN ROOMS)
    (DESC "Lamp Room")
    (FLAGS LIGHTBIT)
    (DOWN TO TOWER-BASE)
    (ACTION LAMP-ROOM-F)>

<ROUTINE LAMP-ROOM-F (RARG)
    <COND (<=? .RARG ,M-LOOK>
           <TELL "Glass on every side and the storm beyond it. In the middle
stands the great lamp in its brass cage." CR>)>>

<OBJECT GREAT-LAMP
    (IN LAMP-ROOM)
    (DESC "great lamp")
    (SYNONYM LAMP CAGE WICK)
    (ADJECTIVE GREAT BRASS)
    (FLAGS NDESCBIT)
    (ACTION GREAT-LAMP-F)>

<GLOBAL LAMP-FILLED <>>

<ROUTINE GREAT-LAMP-F ()
    <COND (<VERB? EXAMINE>
           <TELL "The wick is " <COND (,LAMP-FILLED "soaked in oil") (ELSE "dry")>
                 " and the lamp is " <COND (,LAMP-LIT "burning") (ELSE "dark")> "." CR>)
          (<VERB? FILL>
           <COND (,LAMP-FILLED <TELL "It is full." CR>)
                 (<NOT <IN? ,OILCAN ,WINNER>> <TELL "You have nothing to fill it with." CR>)
                 (ELSE <SETG LAMP-FILLED T> <SETG SCORE <+ ,SCORE 5>>
                       <TELL "You pour the oil into the reservoir until the wick is dark with it." CR>)>)
          (<VERB? LIGHT>
           <COND (,LAMP-LIT <TELL "It is already burning." CR>)
                 (<NOT <IN? ,MATCHBOX ,WINNER>> <TELL "You have nothing to light it with." CR>)
                 (<NOT ,LAMP-FILLED> <TELL "The match flares and dies against the dry wick." CR>)
                 (ELSE <SETG LAMP-LIT T> <SETG SCORE <+ ,SCORE 15>>
                       <TELL "The wick catches. Light pours through the lenses and
out across the water, and far below the ship's lights swing slowly away from
the rocks." CR CR>
                       <TELL "You have done the keeper's work." CR>
                       <V-SCORE>
                       <QUIT>)>)>>

"FILL and WAKE come from the library; LIGHT is new."
<SYNTAX FILL OBJECT WITH OBJECT = V-FILL>
<SYNTAX LIGHT OBJECT = V-LIGHT>
<SYNTAX LIGHT OBJECT WITH OBJECT = V-LIGHT>

<ROUTINE V-LIGHT () <TELL "You can't light that." CR>>

;"---- the storm ---------------------------------------------------------"

<ROUTINE I-STORM ()
    <SETG STORM-TURNS <+ ,STORM-TURNS 1>>
    <COND (<=? ,STORM-TURNS 15> <TELL CR "The wind rises; rain begins to drum on every surface." CR>)
          (<=? ,STORM-TURNS 30> <TELL CR "Through the rain you see the ship's lights, very near the rocks now." CR>)
          (<=? ,STORM-TURNS 40> <JIGS-UP "There is a terrible sound from the rocks, carried on the wind.">)>>

<ROUTINE GO ()
    <CRLF>
    <TELL "The keeper's cough wakes you. The light is out, and a storm is coming." CR>
    <CRLF>
    <V-VERSION>
    <CRLF>
    <SETG HERE ,COTTAGE>
    <MOVE ,PLAYER ,HERE>
    <V-LOOK>
    <QUEUE I-STORM -1>
    <MAIN-LOOP>>
