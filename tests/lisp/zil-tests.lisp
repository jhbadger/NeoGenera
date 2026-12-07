;;;; zil-tests.lisp -- the ZIL Tool Kit: the MDL reader and evaluator, translating and linking games, the Z-machine run
;;;; time (objects, properties, tables, text, SAVE, RESTORE and UNDO), the built-in ZILF library, the Listener commands
;;;; and ZIL mode in the editor.

(in-package :cl)

(defun zil-has (text part) (and (%string-search part text 0) t))

(defun mdl (text) "The printed value of the MDL TEXT, evaluated in a fresh world." (zil-reset) (zil-eval-to-string text))

;;; ---- MDL ---------------------------------------------------------------------------------------------------------------

(deftest zil-mdl-reader
  (zil-reset)
  (flet ((rt (s) (zil-unparse (zil-read-one s))))
    (is-equal "<FOO 1 \"two\" (3 4) [5]>" (rt "<FOO 1 \"two\" (3 4) [5]>"))
    (is-equal ".X" (rt ".X"))
    (is-equal ",Y" (rt ",Y"))
    (is-equal "'Z" (rt "'Z"))
    (is-equal "<>" (rt "<>"))
    (is-equal "LVAL" (zatom-name (zil-type-of (zil-read-one ".X"))))
    (is-equal "8" (rt "*10*"))
    (is-equal "!\\A" (rt "!\\A"))
    (is-equal "(1 3)" (rt "(1 ;2 3)"))
    (is-equal "7" (rt "%<+ 3 4>"))))

(deftest zil-mdl-evaluation
  (is-equal "15" (mdl "<+ 1 2 <* 3 4>>"))
  (is-equal "144" (mdl "<DEFINE SQ (X) <* .X .X>> <SQ 12>"))
  (is-equal "(1 4 9)" (mdl "<MAPF ,LIST <FUNCTION (X) <* .X .X>> '(1 2 3)>"))
  (is-equal "<>" (mdl "<==? () <>>"))
  (is-equal "T" (mdl "<EMPTY? ()>"))
  (is-equal "(1 2 3 4)" (mdl "<SET L (2 3)> (1 !.L 4)"))
  (is-equal "5" (mdl "<DEFINE F (A \"OPT\" (B 2) \"AUX\" (C 3)) <+ .A .B .C>> <F 0>"))
  (is-equal "6" (zil-eval-to-string "<F 1 2>"))
  (is-equal "10" (mdl "<PROG ((N 0)) <REPEAT () <SET N <+ .N 1>> <COND (<==? .N 10> <RETURN .N>)>>>"))
  (is-equal "\"HELLO\"" (mdl "<SPNAME HELLO>"))
  (is-equal "<+ 1 2>" (mdl "<DEFMAC ADD ('A 'B) <FORM + .A .B>> <EXPAND '<ADD 1 2>>"))
  (is-equal "3" (zil-eval-to-string "<ADD 1 2>"))
  (is (zil-has (mdl "<NO-SUCH-FUNCTION 1>") "Error")))

;;; ---- translating a game without the library ---------------------------------------------------------------------------

(defparameter *zil-test-game*
  "<VERSION ZIP>
<GLOBAL HERE 0> <GLOBAL SCORE 0> <GLOBAL MOVES 0>
<GLOBAL COUNTER 0>
<CONSTANT TBL <TABLE 10 20 30>>
<CONSTANT BTBL <TABLE (BYTE) 1 2 3>>
<CONSTANT LTBL <LTABLE 5 6 7>>
<OBJECT ROOM1 (DESC \"First Room\") (FLAGS LIGHTBIT)>
<OBJECT BALL (IN ROOM1) (DESC \"red ball\") (SIZE 5) (FLAGS TAKEBIT)>
<OBJECT BOX (IN ROOM1) (DESC \"box\") (FLAGS CONTBIT)>
<ROUTINE FACT (N) <COND (<L? .N 2> 1) (T <* .N <FACT <- .N 1>>>)>>
<ROUTINE TWICE (\"OPT\" (X 21)) <* .X 2>>
<ROUTINE GO (\"AUX\" (SUM 0))
    <TELL \"fact 7 = \" N <FACT 7> CR>
    <DO (I 0 2) <SET SUM <+ .SUM <GET ,TBL .I>>>>
    <TELL \"sum \" N .SUM \" byte \" N <GETB ,BTBL 2> \" length \" N <GET ,LTBL 0> CR>
    <TELL \"twice \" N <TWICE> \" \" N <TWICE 5> CR>
    <MAP-CONTENTS (O ,ROOM1) <TELL \"in room: \" D .O CR>>
    <MOVE ,BALL ,BOX>
    <TELL D ,BALL \" is in the \" D <LOC ,BALL> \", size \" N <GETP ,BALL ,P?SIZE> CR>
    <COND (<FSET? ,BALL ,TAKEBIT> <TELL \"takeable\" CR>)>
    <FCLEAR ,BALL ,TAKEBIT>
    <COND (<NOT <FSET? ,BALL ,TAKEBIT>> <TELL \"not now\" CR>)>
    <REPEAT () <SETG COUNTER <+ ,COUNTER 1>> <COND (<G? ,COUNTER 4> <RETURN>)>>
    <TELL \"counter \" N ,COUNTER \" mod \" N <MOD 17 5> \" neg \" N <- 3 10> C 33 CR>
    <QUIT>>")

(deftest zil-translate-and-run
  (let ((out (zil-run-string *zil-test-game* nil)))
    (is (zil-has out "fact 7 = 5040"))
    (is (zil-has out "sum 60 byte 3 length 3"))
    (is (zil-has out "twice 42 10"))
    (is (zil-has out "in room: box"))
    (is (zil-has out "in room: red ball"))
    (is (zil-has out "red ball is in the box, size 5"))
    (is (zil-has out "takeable"))
    (is (zil-has out "not now"))
    (is (zil-has out "counter 5 mod 2 neg -7!")))
  ;; the game's memory is laid out as a Z-machine's: version, dictionary, objects
  (let ((m (zil-compile-string *zil-test-game*)))
    (is-equal 3 (zmachine-version m))
    (is-equal 3 (zmachine-object-count m))
    (is-equal 3 (aref (zmachine-initial-mem m) 0))))

(deftest zil-errors
  (is (handler-case (progn (zil-compile-string "<ROUTINE GO () <NO-SUCH-THING 1>>") nil)
        (zil-error (e) (zil-has (princ-to-string e) "NO-SUCH-THING"))))
  (is (handler-case (progn (zil-compile-string "<ROUTINE START () <QUIT>>") nil)
        (zil-error (e) (zil-has (princ-to-string e) "GO"))))
  (is (handler-case (progn (zil-compile-string "<OBJECT LAMP> <ROUTINE GO () <SETG ,LAMP 1>>") nil)
        (zil-error (e) (zil-has (princ-to-string e) "LAMP is an object, not a variable"))))
  (let ((out (zil-run-string "<ROUTINE GO () <TELL N </ 1 0>>>" nil)))
    (is (zil-has out "ZIL error"))))

;;; Idioms of Infocom's own games, which have their own parser instead of zillib (as The Lurking Horror does).
(defparameter *zil-infocom-idioms* "<VERSION ZIP>
<COND (<GASSIGNED? ZILCH>
       <DEFINE MULTIFROB (X ATMS) <COND (<==? .X ',PRSA> <FORM EQUAL? .X <GVAL <PARSE <STRING \"V?\" <SPNAME <1 .ATMS>>>>>>)>>
       <DEFMAC VERB? (\"ARGS\" ATMS) <MULTIFROB ',PRSA .ATMS>>)>
<TELL-TOKENS (CRLF CR) <CRLF> D ,PRSO <DPRINT-PRSO> D * <DPRINT .X> THE ,PRSO <THE-PRINT-PRSO> THE * <THE-PRINT .X>>
<CONSTANT V?LOOK 3>
<GLOBAL PRSA 3> <GLOBAL PRSO <>> <GLOBAL HERE <>>
<DEFINE THINGS-OF (\"TUPLE\" V) <MAPF ,PLTABLE <FUNCTION (X) <VOC <SPNAME .X> NOUN>> .V>>
<ROOM KITCHEN (DESC \"Kitchen\") (THINGS <THINGS-OF POT PAN>)>
<OBJECT LAMP (IN KITCHEN) (DESC \"lamp\")>
<ROUTINE DPRINT (O) <PRINTD .O>>
<ROUTINE THE-PRINT (O) <TELL \"the \" D .O>>
<ROUTINE THE-PRINT-PRSO () <THE-PRINT ,PRSO>>
<ROUTINE GO () <SETG HERE ,KITCHEN> <SETG PRSO ,LAMP>
  <TELL 'HERE \": \" D ,PRSO \", \" THE ,PRSO \", \" N <GET <GETP ,KITCHEN ,P?THINGS> 0> \" things\" CR>
  <COND (<VERB? LOOK> <TELL \"looking\" CR>)>
  <TELL N ,NEXIT \" \" N ,CEXITFLAG \" \" N ,SERIAL CR>>")

(deftest zil-infocom-idioms
  (let ((out (zil-run-string *zil-infocom-idioms* nil)))
    ;; 'X prints X's name; D ,PRSO falls through to D * because DPRINT-PRSO is never defined; ,PRSO in TELL-TOKENS is a
    ;; token, not an output form; the THINGS table made by a FORM in a property is laid out
    (is (zil-has out "Kitchen: lamp, the lamp, 2 things"))
    ;; ZILCH is assigned, and <==? .X ',PRSA> is true of two ,PRSA forms, so VERB? LOOK compares PRSA with V?LOOK
    (is (zil-has out "looking"))
    ;; the exit constants (version 3) and SERIAL that ZILCH defines
    (is (zil-has out "2 1 0"))))

;;; ---- a game with the library -------------------------------------------------------------------------------------------

(defparameter *zil-walkthrough*
  '("x keeper" "open dresser" "take matches" "e" "u" "n" "take can" "s" "e" "u" "undo" "u" "fill lamp" "light lamp"))

(deftest zil-library-game
  (let* ((m (zil-compile-file "examples/zil/lighthouse.zil"))
         (out (with-output-to-string (*standard-output*) (zil-play m :input *zil-walkthrough* :seed 1))))
    (is-equal 5 (zmachine-version m))
    (is (zil-has out "Keeper's Cottage"))
    (is (zil-has out "Release 1 / Serial number"))
    (is (zil-has out "Feverish and asleep"))
    (is (zil-has out "In the dresser is a box of matches."))
    (is (zil-has out "[Your score has gone up by 5 points.]"))
    (is (zil-has out "You can't go that way."))
    (is (zil-has out "You pick up the oil can."))
    (is (zil-has out "Previous turn undone."))
    (is (zil-has out "until the wick is dark"))
    (is (zil-has out "scored 30 points out of a possible 30")))
  ;; an order with a comma: the library's W?COMMA is the word ","
  (let ((out (with-output-to-string (*standard-output*)
               (zil-play "examples/zil/lighthouse.zil" :input '("keeper, open dresser" "quit" "y") :seed 1))))
    (is (zil-has out "He mumbles"))
    (is (not (zil-has out "I don't understand that sentence")))))

(deftest zil-save-and-restore
  (let ((f "/tmp/zil-test-save.zsav") (m (zil-compile-file "examples/zil/lighthouse.zil")))
    (ignore-errors (delete-file f))
    (let ((out (with-output-to-string (*standard-output*)
                 (zil-play m :seed 7 :input (list "open dresser" "take matches" "save" f "e" "n" "restore" f "inventory")))))
      (is (probe-file f))
      (is (zil-has out "Save to file"))
      ;; after the restore the player is back in the cottage with the matches
      (let ((after (subseq out (search "Restore from file" out))))
        (is (zil-has after "Keeper's Cottage"))
        (is (zil-has after "box of matches"))
        (is (not (zil-has after "Oil Shed")))))
    (let ((data (zil-read-saved-game f)))
      (is-equal "lighthouse" (getf data :game))
      (is (member "take matches" (getf data :log) :test #'equal)))
    (delete-file f)))

;;; ---- the Listener ----------------------------------------------------------------------------------------------------------

(deftest zil-listener-commands
  (let ((out (make-string-output-stream)))
    (let ((*standard-output* out))
      (execute-command-line "ZIL Eval <+ 40 2>")
      (execute-command-line "Compile ZIL Game examples/zil/lighthouse.zil")
      (execute-command-line "Show ZIL Status Line on")
      (execute-command-line "Show ZIL Status Line off")
      (execute-command-line "Compile ZIL Game /no/such/file.zil"))
    (let ((text (get-output-stream-string out)))
      (is (zil-has text "42"))
      (is (zil-has text "lighthouse: version 5"))
      (is (zil-has text "ZIL status line on"))
      (is (zil-has text "there is no file"))))
  (is (find-if (lambda (h) (funcall (car h) "game.zil")) *system-file-handlers*))
  ;; a file name typed with stray blank lines or spaces around it (as a recalled multi-line input leaves) is still found
  (is (%zil-find-game-file (format nil "  examples/zil/lighthouse.zil~%~%")))
  (is (%zil-find-game-file "examples/zil/lighthouse"))
  (multiple-value-bind (wm lw) (make-test-wm 40 100)
    (run-script wm (script-lines ":play zil game examples/zil/lighthouse.zil" "open dresser" "take matches" "quit" "y"))
    (is (pane-has lw "Keeper's Cottage"))
    (is (pane-has lw "You reach into the dresser"))
    (is (pane-has lw "Thanks for playing"))))

;;; ---- ZIL mode ---------------------------------------------------------------------------------------------------------------

(defun zm-editor ()
  (multiple-value-bind (wm ed) (make-editor-wm)
    (setf (buffer-mode (ed-buffer ed)) 'zil-mode)
    (values wm ed (ed-buffer ed))))

(deftest zil-mode-syntax
  (is-equal 'zil-mode (file-mode-for "game.zil")) (is-equal 'zil-mode (file-mode-for "/a/qq.mud"))
  (is-equal '((1 8 :keyword) (9 12 :defname) (16 21 :string)) (zil-line-syntax "<ROUTINE FOO (X \"AUX\" Y)" nil))
  (multiple-value-bind (spans state) (zil-line-syntax "<COND (<==? .X 1> ;\"a comment" nil)
    (is-equal '((1 5 :builtin) (8 11 :keyword) (15 16 :constant) (18 29 :comment)) spans)
    (is-equal :comment state))
  (multiple-value-bind (spans state) (zil-line-syntax "ends\" <TELL \"open" :comment)
    (is-equal '((0 5 :comment) (7 11 :builtin) (12 17 :string)) spans)
    (is-equal :string state))
  (is-equal '((0 3 :constant)) (zil-line-syntax "!\\a" nil)))

(deftest zil-mode-editing
  (multiple-value-bind (wm ed b) (zm-editor)
    (dolist (l '("<ROUTINE F (X)" "<COND (<==? .X 1>" "<TELL \"one\" CR>)" "(T" "<RFALSE>)>>" "<GLOBAL G 1>"))
      (ed-type wm l) (ed-keys wm "C-j"))
    (is-equal (format nil "<ROUTINE F (X)~%    <COND (<==? .X 1>~%           <TELL \"one\" CR>)~%          (T~%           <RFALSE>)>>~%<GLOBAL G 1>~%")
              (buffer-string b))
    (buffer-set-text b "<+ 20 22>") (buf-goto b 0 0)
    (ed-keys wm "C-c C-e")
    (is (zil-has (ed-message ed) "42"))))

;;; ---- documentation ---------------------------------------------------------------------------------------------------------

(deftest zil-documentation-and-package
  (is (find-document :zil-manual))
  (is (fboundp 'zil:play))
  (is (fboundp 'zil:compile-file))
  (is (assoc "parser.zil" *zil-library-files* :test #'string=)))
