;;;; 30-gb-build.lisp -- the Game Boy Tool Kit: putting a ROM together.
;;;;
;;;; BUILD-ROM compiles MAIN and everything reachable from it, lays out memory, adds the start-up code and links.
;;;;
;;;;   0000 interrupt vectors   0100 header   0150 start-up, routines, tables, strings, tile pictures (to 7FFF)
;;;;   In cartridges of 64 KB to 2 MB, 4000-7FFF is a window.  Bank 1 is in it, so that all of the above works as in 32 KB, except
;;;;   while a routine at the start of the ROM reads a table from banks 2 to 127 (%BUILD-ONCE, %MOVE-TABLES).
;;;;   When that is not enough, code is in several banks (%LINK-BANKS).  Then 0000-3FFF has what must always be there: start-up, assembly
;;;;   code, everything whose address the game may use, and the routines called most.  Banks 1 to 127 have the other routines, then tables.
;;;;   C000 the sprite table (copied to the hardware each frame), variables, frames that do not fit in high memory;  E000 down: stack
;;;;   FF80 the ten bytes of code that copy the sprite table, then the routines' frames, where instructions are shorter

(in-package :gameboy)

(defstruct (%rom (:constructor %make-rom)) title bytes symbols listing code-size free ram-size banks moved bank-free
  far-code)                  ; the bytes of code in other banks, if there are any

(defmethod print-object ((r %rom) stream)
  (format stream "#<GAME BOY ROM ~S, ~D bytes free>" (%rom-title r) (%rom-free r)))

(defparameter *%frame-base* #xFF8A)
(defparameter *%frame-limit* #xFFFF)
(defparameter *%ram-limit* #xDF00 "Above it is the stack.")

(defun %reachable (names)
  "The routines NAMES call, directly or not, compiled; callees come before their callers.  A cycle is an error."
  (let ((done nil))
    (labels ((visit (name path)
               (let ((r (%find-routine name)))
                 (when (member name path)
                   (let ((cycle (reverse (cons name (ldiff path (cdr (member name path)))))))
                     (%fail "Routines cannot be recursive, because their variables have fixed places: ~{~A~^ calls ~}" cycle)))
                 (unless (member r done)
                   (when (eq (%routine-state r) nil) (%compile-routine r) (setf (%routine-state r) :compiled))
                   (dolist (c (%routine-calls r)) (visit c (cons name path)))
                   (push r done)))))
      (dolist (n names) (visit n nil))
      (nreverse done))))

(defun %place-frames (roots start)
  "Give each routine reachable from ROOTS the first offset, from START on, above the frames of all its callers.  Returns the
offsets, as a hash table, and where the last frame ends."
  (let ((offsets (make-hash-table)) (end start))
    (dolist (n roots) (setf (gethash n offsets) start))
    (dolist (r (reverse (%reachable roots)))              ; callers before callees
      (let ((mine (gethash (%routine-name r) offsets start)))
        (setq end (max end (+ mine (%routine-frame-size r))))
        (dolist (c (%routine-calls r))
          (setf (gethash c offsets) (max (gethash c offsets start) (+ mine (%routine-frame-size r)))))))
    (values offsets end)))

(defun %interrupt-routines ()
  (let ((l nil))
    (maphash (lambda (name r)
               (when (%routine-interrupt r)
                 (let ((other (find (%routine-interrupt r) l :key #'%routine-interrupt)))
                   (when other (%fail "~A and ~A are both for the ~A interrupt" name (%routine-name other) (%routine-interrupt r))))
                 (push r l)))
             (%game-routines *game*))
    (sort l #'string< :key (lambda (r) (symbol-name (%routine-name r))))))

(defun %place-all-frames (main handlers ram)
  "Fill in *%FRAMES*.  Interrupt routines get memory above MAIN's.  A frame that does not fit in high memory goes to RAM; returns
the end of the RAM used."
  (multiple-value-bind (offsets end) (%place-frames main 0)
    (let ((high (- *%frame-limit* *%frame-base*)) (all (list offsets)))
      (when handlers
        (let ((mine (%reachable main)) (names (mapcar #'%routine-name handlers)))
          (dolist (r (%reachable names))
            (when (and (member r mine) (> (%routine-frame-size r) 0))
              (%fail "~A has variables and is used both by MAIN and by an interrupt routine" (%routine-name r))))
          (multiple-value-bind (more last) (%place-frames names end) (setq end last) (push more all))))
      (dolist (table all)
        (maphash (lambda (name o)
                   (let ((size (%routine-frame-size (%find-routine name))))
                     (when (> size 0)
                       (setf (gethash name *%frames*) (if (<= (+ o size) high) (+ *%frame-base* o) (+ ram o))))))
                 table))
      (if (> end high) (+ ram end) ram))))

(defun %object-bytes (o) (* (%size (%object-type o)) (%object-count o)))
(defun %saved-objects () (remove-if-not #'%object-saved (reverse (%game-order *game*))))

(defun %place-ram ()
  "Addresses for the variables, the library's sprite table first and those of DEFSAVE together at the end; returns the end."
  (let ((a #xC000))
    (dolist (o (append (remove-if #'%object-saved (reverse (%game-order *game*))) (%saved-objects))
               (progn (when (%banked-p) (setf (gethash "%BANK" *%symbols*) a a (+ a 1))) a))
      (unless (or (%object-rom o) (%object-address o))
        (setf (gethash (%object-label o) *%symbols*) a)
        (setq a (+ a (%object-bytes o)))))))

(defun %banked-p () (> (%game-size *game*) 32))

(defun %font-bytes ()
  "The built-in letters, characters 32 to 126, as tiles in colour 3."
  (loop for g across *image-font*
        nconc (loop for y from 0 below 8
                    nconc (let ((b 0))
                            (dotimes (x 5) (when (logbitp y (nth x g)) (setq b (logior b (ash #x40 (- x))))))
                            (list b b)))))

(defun %data-items (values type)
  "VALUES as :DB instructions of up to 16 bytes."
  (let ((bytes (if (= (%size type) 1) values (mapcan (lambda (v) (list (logand v 255) (ash v -8))) values))) (items nil))
    (loop while bytes
          do (let ((l nil)) (loop repeat 16 while bytes do (push (pop bytes) l)) (push (cons :db (nreverse l)) items)))
    (nreverse items)))

(defun %initial-values ()
  "Code that gives the variables with initial values those values, and the tables it copies them from."
  (let ((code nil) (data nil))
    (dolist (o (reverse (%game-order *game*)))
      (let ((v (%object-value o)) (label (format nil "~A.initial" (%object-label o))))
        (when (and v (not (%object-rom o)) (some (lambda (x) (/= x 0)) v))
          (let ((items (%data-items (copy-list v) (%object-type o))))
            (setq code (append code (list (list :ld :hl label) (list :ld :de (%object-label o))
                                          (list :ld :bc (* (length v) (%size (%object-type o)))) (list :call "%COPY")))
                  data (append data (cons (list :label label) items)))))))
    (values code data)))

(defun %load-tiles-code (label address count)
  "Start-up code that copies the bytes at LABEL to video memory."
  `(,@(when (member label *%far* :test #'string=) `((:ld :a (:bank ,label)) (:ld (:mem #x2000) :a)))
    (:ld :hl ,label) (:ld :de ,address) (:ld :bc ,count) (:call "%COPY")))

(defun %startup (interrupts)
  "The start-up code; INTERRUPTS is the value of the interrupt-enable register."
  `((:label "start") (:di) (:ld :sp #xE000)
    ,@(when (%game-color *game*) '((:ld :e :a)))                                    ; 11 on a Game Boy Color
    (:label "start.wait") (:ld :a (:mem #xFF44)) (:cp 144) (:jmp :c "start.wait")   ; the screen may only be turned off in vertical blank
    (:xor :a) (:ld (:mem #xFF40) :a)
    (:ld :hl #xC000) (:ld :bc #x1FF0) (:call "%CLEAR") (:ld :hl #x8000) (:ld :bc #x2000) (:call "%CLEAR")
    (:ld :hl #xFE00) (:ld :bc 160) (:call "%CLEAR") (:ld :hl #xFF80) (:ld :bc 127) (:call "%CLEAR")
    ,@(when (%game-color *game*)
        '((:ld :a :e) (:cp #x11) (:jmp :nz "start.greys")
          (:ld :a 1) (:ld (:mem "COLOR-SCREEN") :a) (:ld (:mem #xFF4F) :a) (:ld :hl #x8000) (:ld :bc #x2000) (:call "%CLEAR")
          (:xor :a) (:ld (:mem #xFF4F) :a) (:label "start.greys")))
    (:ld :hl "dma") (:ld :de #xFF80) (:ld :bc 10) (:call "%COPY")
    ,@(when (%game-font *game*) (%load-tiles-code "font" #x8200 (* 95 16)))
    ,@(when (%game-tiles *game*) (%load-tiles-code "tiles" #x8800 (* 16 (length (%game-tiles *game*)))))
    ,@(when (%banked-p) '((:ld :a 1) (:ld (:mem "%BANK") :a) (:ld (:mem #x2000) :a)))
    (:ld :a #xE4) (:ld (:mem #xFF47) :a) (:ld (:mem #xFF48) :a) (:ld (:mem #xFF49) :a)
    (:ld :a #x80) (:ld (:mem #xFF26) :a) (:ld :a #x77) (:ld (:mem #xFF24) :a) (:ld :a #xFF) (:ld (:mem #xFF25) :a)
    ,@(%initial-values)
    ,@(when (%game-color *game*) '((:ld :hl "PALETTE-DATA") (:ld :de "%SHOWN") (:ld :bc 128) (:call "%COPY") (:call "%SHOW-COLORS")))
    (:xor :a) (:ld (:mem #xFF0F) :a) (:ld :a ,interrupts) (:ld (:mem #xFFFF) :a)
    (:ld :a #x93) (:ld (:mem #xFF40) :a)
    (:ei) (:call "MAIN")
    (:label "stop") (:halt) (:nop) (:jmp nil "stop")
    (:label "dma") (:ld :a #xC0) (:ld (:mem #xFF46) :a) (:ld :a 40) (:db #x3D #x20 #xFD) (:ret)))

(defun %with-bank-1 (label)
  "Code that calls the interrupt routine LABEL.  With more than two banks, it may have interrupted the reading of another one."
  (if (%banked-p)
      `((:ld :a (:mem "%BANK")) (:push :af) (:ld :a ,(if *%code-banks* (list :bank label) 1)) (:ld (:mem "%BANK") :a) (:ld (:mem #x2000) :a)
        (:call ,label)
        (:pop :af) (:ld (:mem "%BANK") :a) (:ld (:mem #x2000) :a))
      `((:call ,label))))

(defun %interrupt-entry (h)
  "The label an interrupt vector jumps to for the routine H."
  (format nil (if (%banked-p) "~A.entry" "~A") (%routine-name h)))

(defun %vblank-handler (hook)
  "Once a frame: copy the sprite table, change the tiles SET-TILE asked for, set the scroll registers, call the game's routine."
  `((:label "vblank") (:push :af) (:push :bc) (:push :de) (:push :hl)
    (:call #xFF80)
    ,@(when (%game-color *game*)                  ; new colours take as long as many tiles, which wait for the next frame then
        '((:ld :a (:mem "%NEW-COLORS")) (:or :a) (:jmp :z "vblank.queue")
          (:xor :a) (:ld (:mem "%NEW-COLORS") :a) (:call "%SHOW-COLORS") (:jmp nil "vblank.scroll") (:label "vblank.queue")))
    (:ld :a (:mem "%QUEUED")) (:or :a) (:jmp :z "vblank.scroll")
    ,@(if (%game-color *game*)
          ;; the stack pointer reads the queue, or 40 tiles with their attributes would take too long
          '((:ld :b :a) (:ld (:mem "%STACK") :sp) (:ld :sp "%QUEUE") (:ld :c #x4F) (:xor :a)
            (:label "vblank.next") (:pop :hl) (:pop :de) (:ld (:hl) :e) (:inc :a) (:ld (:c) :a) (:ld (:hl) :d) (:dec :a) (:ld (:c) :a)
            (:dec :b) (:jmp :nz "vblank.next")
            (:ld :hl "%STACK") (:ld :a (:hl+)) (:ld :h (:hl)) (:ld :l :a) (:ld :sp :hl))
          '((:ld :b :a) (:ld :hl "%QUEUE")
            (:label "vblank.next") (:ld :a (:hl+)) (:ld :e :a) (:ld :a (:hl+)) (:ld :d :a) (:ld :a (:hl+)) (:ld (:de) :a) (:dec :b) (:jmp :nz "vblank.next")))
    (:xor :a) (:ld (:mem "%QUEUED") :a)
    (:label "vblank.scroll")
    (:ld :a (:mem "SCROLL-X")) (:ld (:mem #xFF43) :a) (:ld :a (:mem "SCROLL-Y")) (:ld (:mem #xFF42) :a)
    (:ld :hl "FRAME-COUNT") (:inc (:hl)) (:ld :a 1) (:ld (:mem "%NEW-FRAME") :a)
    ,@(when hook (%with-bank-1 (symbol-name (%routine-name hook))))
    (:pop :hl) (:pop :de) (:pop :bc) (:pop :af) (:reti)))

;;; ---- tables, and the banks they are in -----------------------------------------------------------------------------------------------

(defun %bytes-object (label bytes)
  (%make-object :name (intern label :keyword) :label label :type :u8 :dims (list (length bytes)) :rom t :value bytes))

(defun %tileset-object (set)
  (%bytes-object (format nil "~A.tiles" (%tileset-name set)) (apply #'append (%tileset-tiles set))))

(defun %tileset-colors-object (set)
  (let ((o (%bytes-object (format nil "~A.palettes" (%tileset-name set)) (%tileset-colors set)))) (setf (%object-near o) t) o))

(defun %rom-tables ()
  "The tables of the game, and its tiles and letters, which only the start-up code reads.  Two lists."
  (values (append (remove-if-not #'%object-rom (reverse (%game-order *game*)))
                  (mapcar #'%tileset-object (reverse (%game-tilesets *game*)))
                  (when (%game-color *game*) (mapcar #'%tileset-colors-object (reverse (%game-tilesets *game*)))))
          (append (when (%game-font *game*) (list (%bytes-object "font" (%font-bytes))))
                  (when (%game-tiles *game*) (list (%bytes-object "tiles" (apply #'append (reverse (%game-tiles *game*)))))))))

(defun %table-items (o) (cons (list :label (%object-label o)) (%data-items (copy-list (%object-value o)) (%object-type o))))

(defvar *%move-everything* nil "For tests: move every table that can be moved, whether there is room for it or not; if :CODE, routines too.")

(defun %movable-tables ()
  "What is only copied to video memory first, since moving that costs no time, and then the largest tables."
  (multiple-value-bind (tables loaded) (%rom-tables)
    (flet ((copied-p (o) (or (member o loaded) (null (gethash (%object-name o) (%game-objects *game*))))))
      (stable-sort (remove-if (lambda (o) (or (%far-p o) (%object-near o) (> (%object-bytes o) 16384) (member (%object-label o) *%pinned* :test #'string=)))
                              (append loaded tables))
                   #'> :key (lambda (o) (+ (%object-bytes o) (if (copied-p o) 100000 0)))))))

(defun %move-tables (excess)
  "Choose tables that make up at least EXCESS bytes and add them to *%FAR*.  Returns whether there were any."
  (let ((free (%movable-tables)))
    (prog1 (and free t)
      (loop while (and free (> excess 0))
            do (let ((o (pop free))) (push (%object-label o) *%far*) (setq excess (- excess (%object-bytes o))))))))

(defun %place-far-tables (rom &optional (first 2) code)
  "Store the tables of *%FAR* and the texts of *%FAR-STRINGS* in the banks from FIRST on, the largest first, each in the first bank
with room.  CODE lists the bytes of code in each of these banks.  Returns the bytes that are left."
  (multiple-value-bind (tables loaded) (%rom-tables)
    (let* ((far (stable-sort (append (remove-if-not #'%far-p (append loaded tables))
                                     (mapcar (lambda (s) (%bytes-object (cdr s) (append (map 'list #'char-code (car s)) '(0)))) *%far-strings*))
                             #'> :key #'%object-bytes))
           (banks (floor (length rom) 16384)) (used (make-array (+ banks (length code) (length far)) :initial-element 0)) (needed (+ first (length code))))
      (loop for n in code for b from first do (setf (aref used b) n))
      ;; Find places as if there were always another bank, so that if there are too few, the error can say which size has enough.
      (dolist (o far)
        (let* ((n (%object-bytes o)) (b (loop for b from first when (<= (+ (aref used b) n) 16384) return b)))
          (setf (gethash (%object-label o) *%symbols*) (+ #x4000 (aref used b)) (gethash (%object-label o) *%banks*) b
                (aref used b) (+ (aref used b) n) needed (max needed (+ b 1)))))
      (when (> needed banks)
        (%fail "The game is too big: ~:[the tables do~;code and tables do~] not fit in the ~D KB cartridge~@[; DEFGAME can make one with :SIZE ~D~]"
               code (%game-size *game*) (find-if (lambda (size) (>= size (* needed 16))) *%sizes*)))
      (dolist (o far)
        (let ((at (+ (* (gethash (%object-label o) *%banks*) 16384) (- (gethash (%object-label o) *%symbols*) #x4000))))
          (dolist (i (%data-items (copy-list (%object-value o)) (%object-type o)))
            (dolist (x (cdr i)) (setf (aref rom at) (logand x 255) at (+ at 1))))))
      (loop for b from first below banks sum (- 16384 (aref used b))))))

(defparameter *%home-routines* '(:%copy :%far-byte :%far-word :%far-copy :%show-colors) "Routines that work while another bank is in the window.")

;;; ---- code in several banks ---------------------------------------------------------------------------------------------------------------

;; The window has the bank of the routine that runs, and %BANK says which that is.  A call to a routine in another bank goes to the
;; label ROUTINE.far in the first 16 KB, eight bytes that load its address and bank and jump to %FAR-CALL, which puts the caller's bank
;; back afterwards.  Calls within a bank, and to the first 16 KB, are plain ones.

(defparameter *%far-call-size* 8)

(defun %code-items (r) (cons (list :label (symbol-name (%routine-name r))) (copy-list (%routine-code r))))

(defun %split-code (routines fixed initial)
  "Decide where ROUTINES go.  FIXED is how many bytes other than routines must be in the first 16 KB, and INITIAL how many come first in
bank 1.  Returns the routines of the first 16 KB, a list of those of each bank from 1 on, and a table of the banks by label."
  (let* ((sizes (make-hash-table :test 'eq)) (calls (make-hash-table :test 'equal)) (where (make-hash-table :test 'equal)) (scatter (eq *%move-everything* :code))
         (home (remove-if-not (lambda (r) (or (%routine-asm r) (%routine-near r))) routines)) (others (remove-if (lambda (r) (member r home)) routines))
         (room (- #x4000 #x150 fixed (* *%far-call-size* (length others)))) (banks nil))
    (labels ((size (r) (gethash r sizes)) (library-p (r) (member (%routine-name r) (%game-library *game*)))
             ;; calls in the source per byte: what gains most from a place where calls cost nothing extra
             (worth (r) (+ (if (library-p r) 1000 0) (/ (gethash (symbol-name (%routine-name r)) calls 0) (max 1 (size r))))))
      (dolist (r routines)
        (setf (gethash r sizes) (values (%lay-out (%routine-code r) 0)))
        (dolist (i (%routine-code r)) (when (member (car i) '(:call :jp)) (dolist (x (cdr i)) (when (stringp x) (incf (gethash x calls 0)))))))
      (dolist (r home) (setq room (- room (size r))))
      (unless scatter
        (dolist (r (stable-sort (copy-list others) #'> :key #'worth))
          (let ((more (- (size r) *%far-call-size*)))
            (when (<= more room) (push r home) (setq room (- room more))))))
      ;; the others in the order of the call graph, which keeps callers and callees together
      (let ((bank nil) (used initial))
        (dolist (r routines)
          (unless (member r home)
            (when (> (size r) 16384)
              (%fail "~A is ~D bytes too long: a routine can have at most 16 KB.  Make two of it" (%routine-name r) (- (size r) 16384)))
            (when (or (> (+ used (size r)) 16384) (and scatter bank (< (+ (length banks) 3) (floor (%game-size *game*) 16))))
              (push (nreverse bank) banks) (setq bank nil used 0))
            (push r bank) (setq used (+ used (size r)))
            (setf (gethash (symbol-name (%routine-name r)) where) (+ (length banks) 1))))
        (push (nreverse bank) banks))
      (values (remove-if-not (lambda (r) (member r home)) routines) (nreverse banks) where))))

(defun %link-banks (rom routines startup handlers near initial)
  "Place and store the game with ROUTINES in several banks.  STARTUP, HANDLERS and NEAR, lists of instructions, must be in the first 16 KB;
INITIAL, the first values of variables, goes to bank 1.  Returns where the first 16 KB end, the listing, the bytes of code in other
banks and the bytes free there."
  (let ((rest (append '((:label "data")) near)) (first '((:jp "start") (:jp "vblank"))) (needed nil) (listing nil))
    (multiple-value-bind (home banks where)
        (%split-code routines (reduce #'+ (list first startup handlers rest) :key (lambda (l) (values (%lay-out l 0)))) (values (%lay-out initial 0)))
      (labels ((through (label) (pushnew label needed :test #'string=) (concatenate 'string label ".far"))
               (operand (x bank plain)
                 (cond ((consp x) (cons (car x) (mapcar (lambda (y) (operand y bank nil)) (cdr x))))
                       ((not (stringp x)) x)
                       (t (let ((b (gethash x where))) (if (or (null b) (and plain (eql b bank))) x (through x))))))
               ;; what is not a call or a jump may take the address elsewhere, so it always gets one in the first 16 KB
               (calls (items bank)
                 (mapcar (lambda (i)
                           (if (or (member (car i) '(:label :jmp :db)) (notany (lambda (x) (or (stringp x) (consp x))) (cdr i)))
                               i
                               (cons (car i) (mapcar (lambda (x) (operand x bank (member (car i) '(:call :jp)))) (cdr i)))))
                         items))
               (code (routines bank) (mapcan (lambda (r) (calls (%code-items r) bank)) routines)))
        (maphash (lambda (label bank) (setf (gethash label *%banks*) bank)) where)
        (let* ((placed (loop for l in banks for b from 1
                             collect (let ((items (append (when (= b 1) initial) (code l b))))
                                       (multiple-value-bind (end sizes long) (%lay-out items #x4000)
                                         (dolist (i items) (when (eq (car i) :label) (setf (gethash (cadr i) *%banks*) b)))
                                         (list items end sizes long)))))
               (bytes (mapcar (lambda (p) (- (cadr p) #x4000)) placed))
               (home-items (append (code home 0) (calls startup 0)))
               (items (append first home-items handlers '((:label "calls"))
                              (mapcan (lambda (l) `((:label ,(concatenate 'string l ".far")) (:ld :a (:bank ,l)) (:ld :hl ,l) (:jp "%FAR-CALL"))) (reverse needed))
                              rest)))
          (multiple-value-bind (end sizes long) (%lay-out items #x150)
            (when (> end #x4000)
              (%fail "The game is too big: ~D bytes more than the 16 KB that assembly code, texts in quotes that are not printed by PRINT-AT, and tables that cannot be moved have~@[. Not moved, because they are NEAR, their addresses are used or they have more than 16 KB: ~{~A~^, ~}~]"
                     (- end #x4000) (mapcar #'%object-label (remove-if #'%far-p (%rom-tables)))))
            (let ((free (%place-far-tables rom 1 bytes)))
              (setq listing (%store items #x150 #x150 sizes long rom))
              (loop for (items nil sizes long) in placed for b from 1
                    do (setq listing (append listing (%store items #x4000 (* b #x4000) sizes long rom))))
              (values end listing (reduce #'+ bytes) free))))))))

;;; ---- the ROM ---------------------------------------------------------------------------------------------------------------------------

(defun %build-once ()
  "Compile the game with the tables of *%FAR* in other banks.  Returns the ROM or, if that is too much, by how many bytes."
  (let* ((*%context* nil) (*%strings* nil) (*%far-strings* nil) (*%symbols* (make-hash-table :test 'equal)) (*%frames* (make-hash-table))
         (*%banks* (make-hash-table :test 'equal)) (banked (%banked-p))
         (rom (make-array (* 1024 (%game-size *game*)) :initial-element #xFF)) (bank-free (unless *%code-banks* (%place-far-tables rom))))
    (maphash (lambda (n r) (declare (ignore n)) (setf (%routine-state r) nil)) (%game-routines *game*))
    (let* ((handlers (%interrupt-routines)) (names (mapcar #'%routine-name handlers))
           (hook (find :vblank handlers :key #'%routine-interrupt))
           (roots (append '(:main :%copy :%clear) (when *%code-banks* '(:%far-call)) (when (%game-color *game*) '(:%show-colors))))
           (routines (%reachable (append roots names)))
           (home (and banked (remove-if-not (lambda (r) (member (%routine-name r) *%home-routines*)) routines)))
           (ram-end (%place-all-frames roots handlers (%place-ram)))
           (*%context* nil))
      (when (> ram-end *%ram-limit*) (%fail "The variables need ~D bytes more memory than there is" (- ram-end *%ram-limit*)))
      (dolist (i *%interrupts*)
        (let ((h (find (car i) handlers :key #'%routine-interrupt)))
          (%link (cond ((eq (car i) :vblank) '((:jp #x153))) (h (list '(:nop))) (t '((:reti)))) (cadr i) #x100 rom)))
      (multiple-value-bind (init initial-tables) (%initial-values)
        (declare (ignore init))
        (multiple-value-bind (tables loaded) (%rom-tables)
          (let ((code (lambda (routines) (mapcan #'%code-items routines)))
                (near (append (mapcan #'%table-items (remove-if #'%far-p tables))
                              (mapcan (lambda (s) (cons (list :label (cdr s)) (%data-items (append (map 'list #'char-code (car s)) '(0)) :u8))) *%strings*)
                              (mapcan #'%table-items (remove-if #'%far-p loaded))))
                (startup (%startup (reduce #'+ handlers :key (lambda (h) (if (eq h hook) 0 (caddr (assoc (%routine-interrupt h) *%interrupts*)))) :initial-value 1)))
                (entries (when banked
                           (mapcan (lambda (h)
                                     `((:label ,(%interrupt-entry h)) (:push :af) ,@(%with-bank-1 (symbol-name (%routine-name h))) (:pop :af) (:ret)))
                                   (remove hook handlers)))))
            (multiple-value-bind (end listing far-code far-free)
                (if *%code-banks*
                    (%link-banks rom routines startup (append entries (%vblank-handler hook)) near initial-tables)
                    (%link (append '((:jp "start") (:jp "vblank"))
                                   (funcall code home)
                                   entries
                                   (when banked (%vblank-handler hook))
                                   startup
                                   (unless banked (%vblank-handler hook))
                                   (funcall code (remove-if (lambda (r) (member r home)) routines))
                                   '((:label "data"))
                                   initial-tables
                                   near)
                           #x150 #x8000 rom (and banked (lambda (excess) (return-from %build-once excess)))))
              (dolist (h handlers)
                (unless (eq h hook)
                  (%link (list (list :jp (%interrupt-entry h))) (cadr (assoc (%routine-interrupt h) *%interrupts*)) #x100 rom)))
              (%link '((:nop) (:jp #x150)) #x100 #x104 rom)
              (loop for a from #x134 to #x14F do (setf (aref rom a) 0))
              (%write-header rom (%game-title *game*) (and (%saved-objects) t) (%game-color *game*))
              (let ((symbols nil))
                (maphash (lambda (k v) (push (cons k v) symbols)) *%symbols*)
                (%make-rom :title (%game-title *game*) :bytes rom :symbols (sort symbols (lambda (a b) (if (= (cdr a) (cdr b)) (string< (car a) (car b)) (< (cdr a) (cdr b)))))
                           :listing listing :code-size (- end #x150) :free (- (if *%code-banks* #x4000 #x8000) end) :ram-size (- ram-end #xC000)
                           :banks *%banks* :moved (reverse *%far*) :bank-free (or far-free (and banked bank-free)) :far-code far-code)))))))))

(defun build-rom ()
  "Compile the current game, starting at its routine MAIN; returns the ROM, an object WRITE-ROM and ROM-LISTING accept."
  (let* ((*game* (%the-game)) (*%context* nil) (*%far* nil) (*%pinned* nil) (*%code-banks* nil)
         (main (%find-routine :main)) (everything (and (%banked-p) *%move-everything*)))
    (unless (and main (null (%routine-params main)) (not (%routine-interrupt main)))
      (%fail "A game needs a routine MAIN with no parameters, where it starts"))
    (when (%game-color *game*) (%prepare-colors))
    ;; Reading a table in another bank takes other code, and which tables may be moved is known when all has been compiled: so compile,
    ;; move what does not fit, and compile again.  Every round moves something, or puts code in several banks, which is the last thing to try.
    (loop
      (let ((r (%build-once)))
        (cond (everything (%move-tables 1000000) (setq *%code-banks* (eq everything :code) everything nil))
              ((not (integerp r)) (return r))
              ((%move-tables r))
              (t (setq *%code-banks* t)))))))

(defun write-rom (path &key (rom (build-rom)) (symbols t))
  "Write the current game (or ROM, made by BUILD-ROM) to the file PATH, a .gb file for any Game Boy emulator.  With SYMBOLS, the names
of routines and variables go to a .sym file beside it, which emulators' debuggers read.  Returns the ROM."
  (with-open-file (o path :direction :output :if-exists :supersede :if-does-not-exist :create)
    (write-sequence (%rom-bytes rom) o))
  (when symbols
    (with-open-file (o (make-pathname :type "sym" :defaults (pathname path)) :direction :output :if-exists :supersede :if-does-not-exist :create)
      (dolist (s (%rom-symbols rom))
        (format o "~2,'0X:~(~4,'0X~) ~A~%" (if (and (%rom-bank-free rom) (<= #x4000 (cdr s) #x7FFF)) (gethash (car s) (%rom-banks rom) 1) 0) (cdr s) (car s)))))
  (format t "~&~A: ~D bytes of code and tables~:[~; in the first 16 KB~], ~D free; ~D bytes of variables~%"
          path (%rom-code-size rom) (%rom-far-code rom) (%rom-free rom) (%rom-ram-size rom))
  (when (%rom-bank-free rom)
    (format t "In other banks: ~@[~D bytes of code, ~]~:[nothing~;~:*~{~(~A~)~^, ~}~]; ~D bytes free there~%" (%rom-far-code rom) (%rom-moved rom) (%rom-bank-free rom)))
  rom)

(defun %operand-text (x)
  (cond ((integerp x) (format nil "$~(~2,'0X~)" x))
        ((stringp x) x)
        ((keywordp x) (string-downcase (symbol-name x)))
        ((eq (car x) :mem) (format nil "[~A]" (%operand-text (cadr x))))
        ((eq (car x) :frame) (format nil "~A:~D" (cadr x) (caddr x)))
        ((member (car x) '(:+ :-)) (format nil "~A~A~A" (%operand-text (cadr x)) (symbol-name (car x)) (%operand-text (caddr x))))
        ((member (car x) '(:lo :hi :bank)) (format nil "~(~A~)(~A)" (car x) (%operand-text (cadr x))))
        (t (format nil "[~(~A~)]" (car x)))))

(defun rom-listing (rom &optional routine (stream *standard-output*))
  "Print the assembly code of ROM, or of its routine named ROUTINE."
  (let ((on (null routine)) (name (and routine (symbol-name (%key routine)))))
    (dolist (l (%rom-listing rom) (values))
      (let ((i (cdr l)))
        (if (eq (car i) :label)
            (progn (when (and name (not (find #\. (cadr i)))) (setq on (string= name (cadr i))))
                   (when on (format stream "~&~(~4,'0X~)  ~A:~@[  ; in bank ~D~]~%" (car l) (cadr i)
                                    (and (%rom-far-code rom) (<= #x4000 (car l) #x7FFF) (gethash (cadr i) (%rom-banks rom))))))
            (when on (format stream "~&~(~4,'0X~)      ~(~A~)~@[ ~{~A~^, ~}~]~%" (car l) (car i) (mapcar #'%operand-text (remove nil (cdr i))))))))))

(defvar *emulator* nil
  "The command that PLAY-ROM starts, a list of strings; :ROM stands for the file.  For example, with RetroArch on a Mac:
(\"open\" \"-n\" \"-a\" \"RetroArch\" \"--args\" \"-L\" \"/path/to/gambatte_libretro.dylib\" :rom).")

(defun play-rom (path &key (rom (build-rom)))
  "Write the current game to PATH and start it in *EMULATOR*."
  (unless *emulator* (%fail "Set *EMULATOR* to the command that starts your emulator first"))
  (write-rom path :rom rom)
  (let ((file (namestring (truename path))))
    (run-program (car *emulator*) (mapcar (lambda (a) (if (eq a :rom) file a)) (cdr *emulator*)))
    rom))
