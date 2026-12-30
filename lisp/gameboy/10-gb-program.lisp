;;;; 10-gb-program.lisp -- the Game Boy Tool Kit: the game being built, its definitions (constants, variables, data, tiles, routines,
;;;; macros, pools) and their types.
;;;;
;;;; DEFGAME starts a game; the definitions after it go into *GAME*.  They are only recorded: routines are compiled by BUILD-ROM, so
;;;; they can call routines defined later, and those MAIN never reaches are left out of the ROM.

(in-package :gameboy)

(defstruct (%game (:constructor %make-game))
  title font (size 32)       ; SIZE is that of the cartridge in KB
  (color nil)                ; T: colours on a Game Boy Color; :ONLY: the header says that it needs one
  (palettes nil) (tile-colors nil) ; and the number of the palette of each tile that is always there
  (consts (make-hash-table)) (objects (make-hash-table)) (macros (make-hash-table)) (routines (make-hash-table))
  (order nil)                ; objects in reverse order of definition
  (tiles nil)                ; byte lists of the tiles loaded at the start, in reverse
  (next-tile 128)
  (pictures nil)             ; (name first-tile width height set palettes) for each DEFTILES
  (tilesets nil)             ; the sets of tiles LOAD-TILES loads
  (library nil))             ; names the run-time library defines

(defstruct (%object (:constructor %make-object)) name type dims rom value label address near saved)

;; the tiles of a set are numbered from 255 down, each new picture before the others: TILES starts with the tile number NEXT, and COLORS
;; has the number of the palette of each
(defstruct (%tileset (:constructor %make-tileset (name))) name (next 256) (tiles nil) (colors nil))

;; COLORS are lists of red, green and blue; a SPARE palette is shown only after LOAD-PALETTE, in place of the one with its NUMBER
(defstruct (%palette (:constructor %make-palette)) name number colors background sprites spare)

(defstruct (%routine (:constructor %make-routine))
  name params returns interrupt body asm near
  code (frame-size 0) (calls nil) (state nil))

(defvar *game* nil "The game being defined.")
(defvar *%loading-library* nil)

(defun %the-game () (or *game* (%fail "No game yet: start with DEFGAME")))

(defun %key (name)
  "Names are compared as symbols' names, whatever their package: the keyword of the same name."
  (cond ((keywordp name) name)
        ((and name (symbolp name) (not (eq name t))) (intern (symbol-name name) :keyword))
        (t (%fail "~S is not a name" name))))

(defun %norm (x)
  "The source X with every symbol but NIL and T made a keyword."
  (cond ((consp x) (cons (%norm (car x)) (%norm (cdr x))))
        ((and x (symbolp x) (not (eq x t)) (not (keywordp x))) (intern (symbol-name x) :keyword))
        (t x)))

(defun %check-new (key)
  (let ((g (%the-game)))
    (if *%loading-library*
        (push key (%game-library g))
        (when (member key (%game-library g)) (%fail "~A is a name of the run-time library" key)))
    key))

;;; ---- types ---------------------------------------------------------------------------------------------------------------------

(defparameter *%types* '((:u8 1 nil) (:i8 1 t) (:bool 1 nil) (:u16 2 nil) (:i16 2 t) (:fix 2 t) (:ufix 2 nil)))
(defun %type-p (x) (and (symbolp x) (assoc x *%types*) t))
(defun %size (ty) (or (cadr (assoc ty *%types*)) (%fail "An expression with no value is used as a value")))
(defun %signed-p (ty) (caddr (assoc ty *%types*)))
(defun %fix-p (ty) (and (member ty '(:fix :ufix)) t))

(defun %encode-number (v ty &optional lenient)
  "The integer that represents the Lisp number V as a value of type TY.  LENIENT: -1 is accepted as FF for an unsigned type."
  (when (characterp v) (setq v (char-code v)))
  (cond ((eq ty :bool)
         (case v ((nil 0) 0) ((t 1) 1) (t (%fail "~S is not a boolean" v))))
        ((not (realp v)) (%fail "~S is not a number" v))
        (t (let* ((n (cond ((%fix-p ty) (round (* (rational v) 256)))
                           ((integerp v) v)
                           (t (%fail "~S is not an integer, and a ~A is wanted" v ty))))
                  (bits (* 8 (%size ty))) (full (ash 1 bits)))
             (unless (if (%signed-p ty)
                         (<= (- (ash full -1)) n (- (ash full -1) 1))
                         (<= (if lenient (- (ash full -1)) 0) n (- full 1)))
               (%fail "~A does not fit in a ~A" v ty))
             (logand n (- full 1))))))

;;; ---- definitions ---------------------------------------------------------------------------------------------------------------

(defun %define-const (name value)
  (setf (gethash (%check-new (%key name)) (%game-consts (%the-game))) value)
  name)

(defun game-constant (name)
  "The value of the current game's constant NAME (made by DEFCONST or DEFTILES), for Lisp code that computes tables."
  (multiple-value-bind (v found) (gethash (%key name) (%game-consts (%the-game)))
    (if (and found (not (consp v))) v (%fail "~A is not a constant of this game" name))))

(defun %parse-object-type (type)
  "TYPE is a type or (ARRAY type dim...): the element type and the dimensions."
  (let ((ty (%norm type)))
    (cond ((%type-p ty) (values ty nil))
          ((and (consp ty) (eq (car ty) :array) (%type-p (cadr ty)))
           (values (cadr ty)
                   (mapcar (lambda (d)
                             (let ((v (if (integerp d) d (gethash d (%game-consts (%the-game))))))
                               (unless (and (integerp v) (> v 0)) (%fail "~S is not an array dimension" d))
                               v))
                           (cddr ty))))
          (t (%fail "~S is not a type" type)))))

(defun %add-object (o)
  (let* ((g (%the-game)) (key (%check-new (%object-name o))) (old (gethash key (%game-objects g))))
    (when old (setf (%game-order g) (remove old (%game-order g))))
    (setf (gethash key (%game-objects g)) o)
    (push o (%game-order g))
    o))

(defun %flatten (x) (if (or (consp x) (and (vectorp x) (not (stringp x)))) (mapcan #'%flatten (coerce x 'list)) (list x)))

(defun %object-count (o) (if (%object-dims o) (reduce #'* (%object-dims o)) 1))

(defun %define-ram (name type value value-p &optional saved)
  (multiple-value-bind (ty dims) (%parse-object-type type)
    (let ((o (%make-object :name (%key name) :type ty :dims dims :saved saved :label (symbol-name (%key name)))))
      (when value-p
        (let ((l (mapcar (lambda (v) (%encode-number v ty)) (%flatten value))))
          (unless (<= (length l) (%object-count o)) (%fail "~A has ~D initial values for ~D elements" name (length l) (%object-count o)))
          (setf (%object-value o) l)))
      (%add-object o)
      name)))

(defun %define-data (name type value &optional near)
  (let ((values (%flatten value)))
    (multiple-value-bind (ty dims) (%parse-object-type type)
      (let ((o (%make-object :name (%key name) :type ty :dims (or dims (list (length values))) :rom t :near near :label (symbol-name (%key name))
                             :value (mapcar (lambda (v) (%encode-number v ty)) values))))
        (unless (= (length values) (%object-count o)) (%fail "~A has ~D values for ~D elements" name (length values) (%object-count o)))
        (%add-object o)
        name))))

(defun %define-texts (name texts)
  "The TEXTS one after the other, each ended by a zero, and the table NAME-STARTS of where they start."
  (unless texts (%fail "~A has no texts" name))
  (let ((at 0) (starts nil))
    (dolist (x texts)
      (unless (stringp x) (%fail "~S is not a text" x))
      (push at starts) (setq at (+ at (length x) 1)))
    (%define-data (intern (format nil "~A-STARTS" (symbol-name name)) :keyword) :u16 (nreverse starts))
    (%define-data name :u8 (loop for x in texts nconc (append (map 'list #'char-code x) (list 0))))))

(defun %define-hardware (name address &optional (type :u8))
  (%add-object (%make-object :name (%key name) :type type :address address :label address)))

;;; tiles

(defun %pixel-value (c)
  (case c ((#\Space #\. #\0) 0) ((#\- #\1) 1) ((#\+ #\2) 2) ((#\# #\3) 3) (t (%fail "~S is not a pixel: use . - + # or 0 1 2 3" c))))

(defun %tiles-from-pixels (width height pixel)
  "The bytes of the tiles of a WIDTH x HEIGHT picture, tiles left to right and top to bottom; PIXEL maps x and y to 0-3."
  (unless (and (> width 0) (> height 0) (zerop (mod width 8)) (zerop (mod height 8)))
    (%fail "A picture of tiles must be a multiple of 8 pixels wide and high, not ~Dx~D" width height))
  (let ((tiles nil))
    (dotimes (ty (floor height 8))
      (dotimes (tx (floor width 8))
        (let ((bytes nil))
          (dotimes (y 8)
            (let ((lo 0) (hi 0))
              (dotimes (x 8)
                (let ((p (funcall pixel (+ (* tx 8) x) (+ (* ty 8) y))))
                  (setq lo (+ (* 2 lo) (logand p 1)) hi (+ (* 2 hi) (ash p -1)))))
              (push lo bytes) (push hi bytes)))
          (push (nreverse bytes) tiles))))
    (nreverse tiles)))

(defun %tiles-from-image (image)
  "Bright pixels are colour 0 and dark ones colour 3."
  (%tiles-from-pixels (image-width image) (image-height image)
                      (lambda (x y)
                        (let* ((c (logand (image-pixel image x y) #xFFFFFF))
                               (l (floor (+ (* 299 (ash c -16)) (* 587 (logand (ash c -8) 255)) (* 114 (logand c 255))) 1000)))
                          (- 3 (ash l -6))))))

(defun %tileset (name)
  "The set of tiles NAME of the current game, or NIL."
  (find (%key name) (%game-tilesets (%the-game)) :key #'%tileset-name))

(defun %check-tile-numbers ()
  "The tiles that are always there grow up from 128 and those of a set down from 255; they must not meet."
  (dolist (s (%game-tilesets *game*))
    (when (< (%tileset-next s) (%game-next-tile *game*))
      (%fail "Too many tiles: those of the set ~A and those that are always there do not fit in the 128 a game can show" (%tileset-name s)))))

(defun %define-tiles (name rows &optional set palettes)
  "ROWS is a list of strings or (:PNG file); SET names the set of tiles they belong to, if any, and PALETTES are names too."
  (let* ((g (%the-game))
         (image (and (eq (car rows) :png) (read-png-file (cadr rows))))
         (width (if image (image-width image) (length (car rows)))) (height (if image (image-height image) (length rows)))
         (key (%key name)) (old (assoc key (%game-pictures g)))
         (holder (and set (or (%tileset set) (car (push (%make-tileset (%key set)) (%game-tilesets g))))))
         (inks (mapcar #'%need-palette palettes)) (chosen inks) ; the palettes, and that of each tile
         (tiles (if image
                    (if inks
                        (multiple-value-bind (tiles each) (%tiles-in-palettes image inks) (setq chosen each) tiles)
                        (%tiles-from-image image))
                    (let ((w width))
                      (dolist (r rows) (unless (= (length r) w) (%fail "The rows of the tiles ~A have different lengths" name)))
                      (%tiles-from-pixels w (length rows) (lambda (x y) (%pixel-value (char (nth y rows) x)))))))
         ;; defined again with as many tiles, it keeps its numbers, so trying out a drawing does not use up the 128
         (again (and old (eq (nth 4 old) (and set (%key set))) (= (length tiles) (floor (* (caddr old) (cadddr old)) 64))))
         (first (cond (again (cadr old)) (set (- (%tileset-next holder) (length tiles))) (t (%game-next-tile g)))))
    (when (> (+ first (length tiles)) 256) (%fail "Too many tiles: ~A does not fit in the 128 a game can define" name))
    (when (< first 128) (%fail "Too many tiles: ~A does not fit in the 128 a set can have" name))
    (when (find key (%game-palettes g) :key #'%palette-name) (%fail "~A is already the name of a palette; give the tiles their own" name))
    (when (and (cdr inks) (not image)) (%fail "Tiles drawn with characters have one palette; only a picture can choose among several"))
    (%define-const name first)
    (cond ((and again set)
           (loop for tile in tiles for n from (- first (%tileset-next holder)) do (setf (nth n (%tileset-tiles holder)) tile)))
          (again
           (let ((all (%game-tiles g)))            ; the last tile comes first
             (loop for tile in tiles for n from first
                   do (setf (nth (- (%game-next-tile g) 1 n) all) tile))))
          (set (setf (%tileset-next holder) first (%tileset-tiles holder) (append tiles (%tileset-tiles holder))))
          (t (setf (%game-next-tile g) (+ first (length tiles)))
             (dolist (tile tiles) (push tile (%game-tiles g)))))
    (when (%game-color g)
      (let ((numbers (loop for nil in tiles collect (if chosen (%palette-number (if image (pop chosen) (car chosen))) 0))))
        (cond ((null set) (replace (%game-tile-colors g) numbers :start1 first))
              (again (replace (%tileset-colors holder) numbers :start1 (- first (%tileset-next holder))))
              (t (setf (%tileset-colors holder) (append numbers (%tileset-colors holder)))))))
    (let ((*game* g)) (%check-tile-numbers))
    (setf (%game-pictures g) (cons (list key first width height (and set (%key set)) (mapcar #'%key palettes)) (remove old (%game-pictures g))))
    name))

(defun %tile-rows (name)
  "The tiles NAME of the current game as the strings that would draw them."
  (destructuring-bind (key first width height set palettes) (or (assoc (%key name) (%game-pictures (%the-game))) (%fail "This game has no tiles ~A" name))
    (declare (ignore key palettes))
    (let ((tiles (coerce (if set (%tileset-tiles (%tileset set)) (reverse (%game-tiles (%the-game)))) 'vector))
          (base (if set (%tileset-next (%tileset set)) 128)) (across (floor width 8)))
      (loop for y below height
            collect (let ((row (make-string width)))
                      (dotimes (x width row)
                        (let* ((tile (aref tiles (+ (- first base) (* across (floor y 8)) (floor x 8)))) (line (mod y 8)) (bit (- 7 (mod x 8)))
                               (lo (nth (* 2 line) tile)) (hi (nth (+ 1 (* 2 line)) tile)))
                          (setf (char row x) (char ".-+#" (+ (logand 1 (ash lo (- bit))) (* 2 (logand 1 (ash hi (- bit))))))))))))))

(defun %define-map (name legend rows)
  "A map drawn with characters: LEGEND is a list of (character tile), a tile being a number or a constant."
  (let* ((w (length (car rows)))
         (codes (mapcar (lambda (l)
                          (let ((v (if (symbolp (cadr l)) (gethash (%key (cadr l)) (%game-consts (%the-game)) (cadr l)) (cadr l))))
                            (cons (char (string (car l)) 0) v)))
                        legend)))
    (dolist (r rows) (unless (= (length r) w) (%fail "The rows of the map ~A have different lengths" name)))
    (%define-data name (list :array :u8 (length rows) w)
                  (mapcan (lambda (r) (map 'list (lambda (c) (cdr (or (assoc c codes) (%fail "~S is not in the legend of the map ~A" c name)))) r))
                          rows))))

;;; routines and macros

(defparameter *%interrupts* '((:vblank #x40 1) (:stat #x48 2) (:timer #x50 4) (:serial #x58 8) (:joypad #x60 16)))

(defun %define-routine (name params body asm)
  (let* ((key (%check-new (%key name))) (r (%make-routine :name key :asm asm)) (*%context* (symbol-name key)) (body (%norm body)))
    (setf (%routine-params r)
          (mapcar (lambda (p)
                    (unless (and (consp p) (consp (cdr p)) (%type-p (cadr p))) (%fail "Parameters are written (name type), not ~(~S~)" p))
                    p)
                  (%norm params)))
    (loop while (and (consp (car body)) (or (member (caar body) '(:returns :interrupt)) (equal (car body) '(:near))))
          do (let ((o (pop body)))
               (case (car o)
                 (:near (setf (%routine-near r) t))
                 (:returns (if (%type-p (cadr o)) (setf (%routine-returns r) (cadr o)) (%fail "~S is not a type" (cadr o))))
                 (t (unless (assoc (cadr o) *%interrupts*) (%fail "~S is not an interrupt" (cadr o)))
                    (when params (%fail "An interrupt routine takes no parameters"))
                    (setf (%routine-interrupt r) (cadr o))))))
    (when (and (stringp (car body)) (cdr body)) (pop body))
    (setf (%routine-body r) body (gethash key (%game-routines (%the-game))) r)
    name))

(defun %define-macro (name function)
  (setf (gethash (%check-new (%key name)) (%game-macros (%the-game))) function)
  name)

(defun %define-pool (name count fields)
  "COUNT things with FIELDS, each field an array of its own; NAME-FIELD is the accessor and NAME-ACTIVE says which are in use."
  (let ((n (if (integerp count) count (gethash (%key count) (%game-consts (%the-game))))))
    (unless (and (integerp n) (<= 1 n 254)) (%fail "A pool has 1 to 254 members"))
    (dolist (f (cons '(:active :bool) fields))
      (let ((array (intern (format nil "~A-~A" (symbol-name name) (symbol-name (%key (car f)))) :keyword)))
        (%define-ram array (list :array (cadr f) n) nil nil)
        (%define-macro array (lambda (i) (list :aref array i)))))
    (%define-const name (list :pool n))
    name))

;;; ---- the defining macros -------------------------------------------------------------------------------------------------------

(defparameter *%sizes* '(32 64 128 256 512 1024 2048) "The sizes a cartridge can have, in KB.")

(defmacro defgame (name &key (title (string name)) (font t) (size 32) color)
  "Start a new game called NAME: the definitions that follow belong to it, until the next DEFGAME.  TITLE goes in the cartridge header
(15 characters at most).  With :FONT NIL the built-in letters are left out.  SIZE is that of the cartridge in KB: 32, 64, 128,
256, 512, 1024 or 2048.
In the larger ones, tables, maps, texts and tiles that do not fit beside the code are moved to other banks of the ROM, and then code
that still does not fit.
With :COLOR T the game has colours on a Game Boy Color, and greys on the original; see DEFPALETTE.  :COLOR :ONLY is the same, but marks
the cartridge as one that is only for the Game Boy Color."
  `(progn (%start-game ,title ,font ,size ,color) ',name))

(defmacro defconst (name value &optional documentation)
  "A constant of the game.  VALUE is evaluated by Lisp when the game is defined, so any Lisp function can compute it."
  (declare (ignore documentation))
  `(%define-const ',name ,value))

(defmacro defram (name type &optional (value nil value-p))
  "A variable in the console's memory: TYPE is u8, i8, u16, i16, fix, ufix, bool or (array type dimension...).  It starts as VALUE
(evaluated by Lisp when the game is defined; a list for an array) or zero."
  `(%define-ram ',name ',type ,value ,value-p))

(defmacro defsave (name type &optional (value nil value-p))
  "A variable like those of DEFRAM that SAVE-GAME keeps in the cartridge's battery-backed memory and LOAD-GAME brings back."
  `(%define-ram ',name ',type ,value ,value-p t))

(defmacro deftexts (name &rest texts)
  "A table of texts, for PRINT-TEXT and TEXT-CHAR.  NAME-STARTS is the table of where each of them starts."
  `(%define-texts ',name ',texts))

(defmacro defdata (name type value &key near)
  "A table in the ROM.  TYPE is an element type or (array type dimension...); VALUE, evaluated by Lisp when the game is defined, is a
list (possibly nested) or vector of the elements.  In a cartridge of more than 32 KB, NEAR keeps the table beside the code, where
reading it is faster."
  `(%define-data ',name ',type ,value ,near))

(defun %tile-options (rows)
  "The set, the palettes and the rest of ROWS, the part of a DEFTILES form after the name."
  (let ((set nil) (palettes nil))
    (loop while (and (consp (car rows)) (member (caar rows) '(:set :palette)))
          do (let ((o (pop rows))) (if (eq (car o) :set) (setq set (cadr o)) (setq palettes (cdr o)))))
    (values set palettes rows)))

(defmacro deftiles (name &rest rows)
  "One or more 8x8 tiles, drawn as strings of the four shades . - + # (or 0 1 2 3), or read from a picture with (:PNG \"file.png\").
NAME becomes the number of the first; the others follow, left to right and top to bottom.  The tiles are loaded when the game starts,
unless (:SET set) comes before the rows: then (LOAD-TILES set) loads them, with the others of that set, in place of another set's.
In a game with colours, (:PALETTE name) before the rows says which DEFPALETTE they have.  The pixels of a picture then get the closest of
its colours, and with (:PALETTE a b...) each tile of a picture has the palette that suits it best."
  (multiple-value-bind (set palettes rows) (%tile-options rows)
    `(%define-tiles ',name ',(if (and (consp (car rows)) (eq (caar rows) :png)) (car rows) rows) ',set ',palettes)))

(defmacro defmap (name legend &rest rows)
  "A map of tiles drawn as strings.  LEGEND lists (character tile), each tile a number or a name made by DEFTILES."
  `(%define-map ',name ',legend ',rows))

(defmacro defroutine (name parameters &body body)
  "A routine in the Tool Kit's Lisp.  PARAMETERS are (name type).  (:RETURNS type) before the body gives it a value, that of the last
form; (:INTERRUPT kind) makes it run at vblank, stat, timer, serial or joypad.  In a cartridge of more than 32 KB, (:NEAR) keeps the
routine in the part of the ROM that is always there, where calling it is fastest."
  `(%define-routine ',name ',parameters ',body nil))

(defmacro defcode (name parameters &body body)
  "A routine in assembly language: instructions such as (ld a (hl)), and symbols for labels.  Parameters are variables in memory:
(ld a (mem x)).  A byte is returned in A, a word in HL.  The routine must end with (ret)."
  `(%define-routine ',name ',parameters ',body t))

(defmacro defgbmacro (name lambda-list &body body)
  "A macro of the game's language, written in Lisp.  The symbols in the arguments it gets are keywords."
  `(%define-macro ',name (lambda ,lambda-list ,@body)))

(defmacro defpool (name count &rest fields)
  "A pool of COUNT things with FIELDS, each (name type).  (NAME-FIELD i) is a place; see SPAWN, DESPAWN and DO-POOL."
  `(%define-pool ',(intern (symbol-name name) :keyword) ',count ',fields))
