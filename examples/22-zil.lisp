;;; The ZIL Tool Kit: Infocom's adventure-game language, translated to Lisp -- examples/zil/lighthouse.zil played through.
;;; expect: scored 30 points out of a possible 30
;; A game is read as MDL, its routines translated to Lisp and compiled, and its memory laid out as a Z-machine's.
(defvar *game* (zil:compile-file "examples/zil/lighthouse.zil"))
(format t "~&~A: version ~D, ~D routines, ~D objects, ~D bytes of memory~%" (zmachine-name *game*) (zmachine-version *game*)
        (length (zmachine-routines *game*)) (zmachine-object-count *game*) (length (zmachine-initial-mem *game*)))

;; Playing it with a list of input lines instead of the keyboard (at the Listener: :Play ZIL Game examples/zil/lighthouse.zil).
;; UNDO takes back a turn; the same seed and input always give the same game.
(zil:play *game* :seed 1
          :input '("examine keeper" "open dresser" "take matches" "east" "north" "take can" "south" "east"
                   "up" "undo" "up" "fill lamp" "light lamp"))

;; MDL, the Lisp ZIL is written in, can be evaluated too.
(format t "~&~A~%" (zil:eval-string "<DEFINE SQ (X) <* .X .X>> <MAPF ,LIST ,SQ '(1 2 3 4)>"))

;; A game without the library: just routines, objects and tables.
(write-string
 (zil:run-string "<VERSION ZIP>
<GLOBAL HERE 0> <GLOBAL SCORE 0> <GLOBAL MOVES 0>
<OBJECT BOX (DESC \"box\")> <OBJECT BALL (IN BOX) (DESC \"ball\")>
<ROUTINE FIB (N) <COND (<L? .N 2> .N) (T <+ <FIB <- .N 1>> <FIB <- .N 2>>>)>>
<ROUTINE GO () <TELL \"fib(20) = \" N <FIB 20> \"; the \" D <FIRST? ,BOX> \" is in the \" D <LOC ,BALL> CR>>"
                 nil))
