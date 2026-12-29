;;;; 30-gb-build.lisp -- the Game Boy Tool Kit: putting a ROM together.
;;;;
;;;; BUILD-ROM compiles MAIN and everything reachable from it, lays out memory, adds the start-up code and links.
;;;;
;;;;   0000 interrupt vectors   0100 header   0150 start-up, routines, tables, strings, tile pictures (to 7FFF)
;;;;   In cartridges of 64, 128 and 256 KB, 4000-7FFF is a window.  Bank 1 is in it, so that all of the above works as in 32 KB, except
;;;;   while a routine at the start of the ROM reads a table from banks 2 to 15.  Only data goes there (%BUILD-ONCE, %MOVE-TABLES).
;;;;   C000 the sprite table (copied to the hardware each frame), variables, frames that do not fit in high memory;  E000 down: stack
;;;;   FF80 the ten bytes of code that copy the sprite table, then the routines' frames, where instructions are shorter

(in-package :gameboy)

(defstruct (%rom (:constructor %make-rom)) title bytes symbols listing code-size free ram-size banks moved bank-free)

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
      `((:ld :a (:mem "%BANK")) (:push :af) (:ld :a 1) (:ld (:mem "%BANK") :a) (:ld (:mem #x2000) :a)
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

(defvar *%move-everything* nil "For tests: move every table that can be moved, whether there is room for it or not.")

(defun %move-tables (excess)
  "Choose tables that make up at least EXCESS bytes and add them to *%FAR*.  What is only copied to video memory goes first, since
that costs no time, and then the largest tables."
  (multiple-value-bind (tables loaded) (%rom-tables)
    (let* ((all (append loaded tables))
           (free (remove-if (lambda (o) (or (%far-p o) (%object-near o) (> (%object-bytes o) 16384)
                                            (member (%object-label o) *%pinned* :test #'string=)))
                            all)))
      (flet ((copied-p (o) (or (member o loaded) (null (gethash (%object-name o) (%game-objects *game*))))))
        (setq free (stable-sort free #'> :key (lambda (o) (+ (%object-bytes o) (if (copied-p o) 100000 0))))))
      (unless free
        (%fail "The game is too big: ~D bytes more than the 32 KB that code, texts in quotes and tables that cannot be moved have~@[. Not moved, because they are NEAR, their addresses are used or they have more than 16 KB: ~{~A~^, ~}~]"
               excess (mapcar #'%object-label (remove-if #'%far-p tables))))
      (loop while (and free (> excess 0))
            do (let ((o (pop free))) (push (%object-label o) *%far*) (setq excess (- excess (%object-bytes o))))))))

(defun %place-far-tables (rom)
  "Store the tables of *%FAR* in the banks after the first two, the largest first, each in the first bank with room.  Returns the
bytes that are left."
  (let* ((banks (floor (length rom) 16384)) (used (make-array banks :initial-element 0)))
    (multiple-value-bind (tables loaded) (%rom-tables)
      (dolist (o (stable-sort (remove-if-not #'%far-p (append loaded tables)) #'> :key #'%object-bytes))
        (let* ((n (%object-bytes o)) (b (loop for b from 2 below banks when (<= (+ (aref used b) n) 16384) return b)))
          (unless b
            (%fail "The game is too big: the tables do not fit in the ~D KB cartridge~:[~;; DEFGAME can make one with :SIZE ~D~]"
                   (%game-size *game*) (< (%game-size *game*) 256) (* 2 (%game-size *game*))))
          (setf (gethash (%object-label o) *%symbols*) (+ #x4000 (aref used b)) (gethash (%object-label o) *%banks*) b)
          (let ((at (+ (* b 16384) (aref used b))))
            (dolist (i (%data-items (copy-list (%object-value o)) (%object-type o)))
              (dolist (x (cdr i)) (setf (aref rom at) (logand x 255) at (+ at 1)))))
          (setf (aref used b) (+ (aref used b) n)))))
    (loop for b from 2 below banks sum (- 16384 (aref used b)))))

(defparameter *%home-routines* '(:%copy :%far-byte :%far-word :%far-copy :%show-colors) "Routines that work while another bank is in the window.")

;;; ---- the ROM ---------------------------------------------------------------------------------------------------------------------------

(defun %build-once ()
  "Compile the game with the tables of *%FAR* in other banks.  Returns the ROM or, if that is too much, by how many bytes."
  (let* ((*%context* nil) (*%strings* nil) (*%symbols* (make-hash-table :test 'equal)) (*%frames* (make-hash-table))
         (*%banks* (make-hash-table :test 'equal)) (banked (%banked-p))
         (rom (make-array (* 1024 (%game-size *game*)) :initial-element #xFF)) (bank-free (%place-far-tables rom)))
    (maphash (lambda (n r) (declare (ignore n)) (setf (%routine-state r) nil)) (%game-routines *game*))
    (let* ((handlers (%interrupt-routines)) (names (mapcar #'%routine-name handlers))
           (hook (find :vblank handlers :key #'%routine-interrupt))
           (roots (append '(:main :%copy :%clear) (when (%game-color *game*) '(:%show-colors))))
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
          (flet ((code (routines) (mapcan (lambda (r) (cons (list :label (symbol-name (%routine-name r))) (copy-list (%routine-code r)))) routines))
                 (near (l) (mapcan #'%table-items (remove-if #'%far-p l))))
            (multiple-value-bind (end listing)
                (%link (append '((:jp "start") (:jp "vblank"))
                               (code home)
                               (when banked
                                 (mapcan (lambda (h)
                                           `((:label ,(%interrupt-entry h)) (:push :af) ,@(%with-bank-1 (symbol-name (%routine-name h))) (:pop :af) (:ret)))
                                         (remove hook handlers)))
                               (when banked (%vblank-handler hook))
                               (%startup (reduce #'+ handlers :key (lambda (h) (if (eq h hook) 0 (caddr (assoc (%routine-interrupt h) *%interrupts*)))) :initial-value 1))
                               (unless banked (%vblank-handler hook))
                               (code (remove-if (lambda (r) (member r home)) routines))
                               '((:label "data"))
                               initial-tables
                               (near tables)
                               (mapcan (lambda (s) (cons (list :label (cdr s)) (%data-items (append (map 'list #'char-code (car s)) '(0)) :u8))) *%strings*)
                               (near loaded))
                       #x150 #x8000 rom (and banked (lambda (excess) (return-from %build-once excess))))
              (dolist (h handlers)
                (unless (eq h hook)
                  (%link (list (list :jp (%interrupt-entry h))) (cadr (assoc (%routine-interrupt h) *%interrupts*)) #x100 rom)))
              (%link '((:nop) (:jp #x150)) #x100 #x104 rom)
              (loop for a from #x134 to #x14F do (setf (aref rom a) 0))
              (%write-header rom (%game-title *game*) (and (%saved-objects) t) (%game-color *game*))
              (let ((symbols nil))
                (maphash (lambda (k v) (push (cons k v) symbols)) *%symbols*)
                (%make-rom :title (%game-title *game*) :bytes rom :symbols (sort symbols (lambda (a b) (if (= (cdr a) (cdr b)) (string< (car a) (car b)) (< (cdr a) (cdr b)))))
                           :listing listing :code-size (- end #x150) :free (- #x8000 end) :ram-size (- ram-end #xC000)
                           :banks *%banks* :moved (reverse *%far*) :bank-free (and banked bank-free))))))))))

(defun build-rom ()
  "Compile the current game, starting at its routine MAIN; returns the ROM, an object WRITE-ROM and ROM-LISTING accept."
  (let* ((*game* (%the-game)) (*%context* nil) (*%far* nil) (*%pinned* nil) (main (%find-routine :main)) (everything (and *%move-everything* (%banked-p))))
    (unless (and main (null (%routine-params main)) (not (%routine-interrupt main)))
      (%fail "A game needs a routine MAIN with no parameters, where it starts"))
    (when (%game-color *game*) (%prepare-colors))
    ;; Reading a table in another bank takes other code, and which tables may be moved is known when all has been compiled: so compile,
    ;; move what does not fit, and compile again.  Every round moves something, or fails.
    (loop
      (let ((r (%build-once)))
        (cond (everything (setq everything nil) (%move-tables 1000000))
              ((integerp r) (%move-tables r))
              (t (return r)))))))

(defun write-rom (path &key (rom (build-rom)) (symbols t))
  "Write the current game (or ROM, made by BUILD-ROM) to the file PATH, a .gb file for any Game Boy emulator.  With SYMBOLS, the names
of routines and variables go to a .sym file beside it, which emulators' debuggers read.  Returns the ROM."
  (with-open-file (o path :direction :output :if-exists :supersede :if-does-not-exist :create)
    (write-sequence (%rom-bytes rom) o))
  (when symbols
    (with-open-file (o (make-pathname :type "sym" :defaults (pathname path)) :direction :output :if-exists :supersede :if-does-not-exist :create)
      (dolist (s (%rom-symbols rom))
        (format o "~2,'0X:~(~4,'0X~) ~A~%" (if (and (%rom-bank-free rom) (<= #x4000 (cdr s) #x7FFF)) (gethash (car s) (%rom-banks rom) 1) 0) (cdr s) (car s)))))
  (format t "~&~A: ~D bytes of code and tables, ~D free; ~D bytes of variables~%" path (%rom-code-size rom) (%rom-free rom) (%rom-ram-size rom))
  (when (%rom-bank-free rom)
    (format t "In other banks: ~:[nothing~;~:*~{~(~A~)~^, ~}~]; ~D bytes free there~%" (%rom-moved rom) (%rom-bank-free rom)))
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
                   (when on (format stream "~&~(~4,'0X~)  ~A:~%" (car l) (cadr i))))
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
