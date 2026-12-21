;;;; 30-gb-build.lisp -- the Game Boy Tool Kit: putting a ROM together.
;;;;
;;;; BUILD-ROM compiles MAIN and everything reachable from it, lays out memory, adds the start-up code and links.
;;;;
;;;;   0000 interrupt vectors   0100 header   0150 start-up, routines, tables, strings, tile pictures (to 7FFF)
;;;;   C000 the sprite table (copied to the hardware each frame), variables, frames that do not fit in high memory;  E000 down: stack
;;;;   FF80 the ten bytes of code that copy the sprite table, then the routines' frames, where instructions are shorter

(in-package :gameboy)

(defstruct (%rom (:constructor %make-rom)) title bytes symbols listing code-size free ram-size)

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

(defun %place-ram ()
  "Addresses for the variables, the library's sprite table first; returns the end."
  (let ((a #xC000))
    (dolist (o (reverse (%game-order *game*)) a)
      (unless (or (%object-rom o) (%object-address o))
        (setf (gethash (%object-label o) *%symbols*) a)
        (setq a (+ a (* (%size (%object-type o)) (%object-count o))))))))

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

(defun %startup (interrupts)
  "The start-up code; INTERRUPTS is the value of the interrupt-enable register."
  `((:label "start") (:di) (:ld :sp #xE000)
    (:label "start.wait") (:ld :a (:mem #xFF44)) (:cp 144) (:jmp :c "start.wait")   ; the screen may only be turned off in vertical blank
    (:xor :a) (:ld (:mem #xFF40) :a)
    (:ld :hl #xC000) (:ld :bc #x1FF0) (:call "%CLEAR") (:ld :hl #x8000) (:ld :bc #x2000) (:call "%CLEAR")
    (:ld :hl #xFE00) (:ld :bc 160) (:call "%CLEAR") (:ld :hl #xFF80) (:ld :bc 127) (:call "%CLEAR")
    (:ld :hl "dma") (:ld :de #xFF80) (:ld :bc 10) (:call "%COPY")
    ,@(when (%game-font *game*) `((:ld :hl "font") (:ld :de #x8200) (:ld :bc ,(* 95 16)) (:call "%COPY")))
    ,@(when (%game-tiles *game*) `((:ld :hl "tiles") (:ld :de #x8800) (:ld :bc ,(* 16 (length (%game-tiles *game*)))) (:call "%COPY")))
    (:ld :a #xE4) (:ld (:mem #xFF47) :a) (:ld (:mem #xFF48) :a) (:ld (:mem #xFF49) :a)
    (:ld :a #x80) (:ld (:mem #xFF26) :a) (:ld :a #x77) (:ld (:mem #xFF24) :a) (:ld :a #xFF) (:ld (:mem #xFF25) :a)
    ,@(%initial-values)
    (:xor :a) (:ld (:mem #xFF0F) :a) (:ld :a ,interrupts) (:ld (:mem #xFFFF) :a)
    (:ld :a #x93) (:ld (:mem #xFF40) :a)
    (:ei) (:call "MAIN")
    (:label "stop") (:halt) (:nop) (:jmp nil "stop")
    (:label "dma") (:ld :a #xC0) (:ld (:mem #xFF46) :a) (:ld :a 40) (:db #x3D #x20 #xFD) (:ret)))

(defun %vblank-handler (hook)
  "Once a frame: copy the sprite table, change the tiles SET-TILE asked for, set the scroll registers, call the game's routine."
  `((:label "vblank") (:push :af) (:push :bc) (:push :de) (:push :hl)
    (:call #xFF80)
    (:ld :a (:mem "%QUEUED")) (:or :a) (:jmp :z "vblank.scroll")
    (:ld :b :a) (:ld :hl "%QUEUE")
    (:label "vblank.next") (:ld :a (:hl+)) (:ld :e :a) (:ld :a (:hl+)) (:ld :d :a) (:ld :a (:hl+)) (:ld (:de) :a) (:dec :b) (:jmp :nz "vblank.next")
    (:xor :a) (:ld (:mem "%QUEUED") :a)
    (:label "vblank.scroll")
    (:ld :a (:mem "SCROLL-X")) (:ld (:mem #xFF43) :a) (:ld :a (:mem "SCROLL-Y")) (:ld (:mem #xFF42) :a)
    (:ld :hl "FRAME-COUNT") (:inc (:hl)) (:ld :a 1) (:ld (:mem "%NEW-FRAME") :a)
    ,@(when hook `((:call ,(symbol-name (%routine-name hook)))))
    (:pop :hl) (:pop :de) (:pop :bc) (:pop :af) (:reti)))

(defun build-rom ()
  "Compile the current game, starting at its routine MAIN; returns the ROM, an object WRITE-ROM and ROM-LISTING accept."
  (let* ((*game* (%the-game)) (*%context* nil) (*%strings* nil) (*%symbols* (make-hash-table :test 'equal)) (*%frames* (make-hash-table))
         (rom (make-array 32768 :initial-element #xFF)) (main (%find-routine :main)))
    (unless (and main (null (%routine-params main)) (not (%routine-interrupt main)))
      (%fail "A game needs a routine MAIN with no parameters, where it starts"))
    (maphash (lambda (n r) (declare (ignore n)) (setf (%routine-state r) nil)) (%game-routines *game*))
    (let* ((handlers (%interrupt-routines)) (names (mapcar #'%routine-name handlers))
           (hook (find :vblank handlers :key #'%routine-interrupt))
           (routines (%reachable (append '(:main :%copy :%clear) names)))
           (ram-end (%place-all-frames '(:main :%copy :%clear) handlers (%place-ram)))
           (*%context* nil))
      (when (> ram-end *%ram-limit*) (%fail "The variables need ~D bytes more memory than there is" (- ram-end *%ram-limit*)))
      (dolist (i *%interrupts*)
        (let ((h (find (car i) handlers :key #'%routine-interrupt)))
          (%link (cond ((eq (car i) :vblank) '((:jp #x153))) (h (list '(:nop))) (t '((:reti)))) (cadr i) #x100 rom)))
      (multiple-value-bind (init tables) (%initial-values)
        (declare (ignore init))
        (multiple-value-bind (end listing)
            (%link (append '((:jp "start") (:jp "vblank"))
                           (%startup (reduce #'+ handlers :key (lambda (h) (if (eq h hook) 0 (caddr (assoc (%routine-interrupt h) *%interrupts*)))) :initial-value 1))
                           (%vblank-handler hook)
                           (mapcan (lambda (r) (cons (list :label (symbol-name (%routine-name r))) (copy-list (%routine-code r)))) routines)
                           '((:label "data"))
                           tables
                           (mapcan (lambda (o) (cons (list :label (%object-label o)) (%data-items (copy-list (%object-value o)) (%object-type o))))
                                   (remove-if-not #'%object-rom (reverse (%game-order *game*))))
                           (mapcan (lambda (s) (cons (list :label (cdr s)) (%data-items (append (map 'list #'char-code (car s)) '(0)) :u8))) *%strings*)
                           (when (%game-font *game*) (cons '(:label "font") (%data-items (%font-bytes) :u8)))
                           (cons '(:label "tiles") (%data-items (apply #'append (reverse (%game-tiles *game*))) :u8)))
                   #x150 #x8000 rom)
          (dolist (h handlers)
            (unless (eq h hook)
              (%link (list (list :jp (symbol-name (%routine-name h)))) (cadr (assoc (%routine-interrupt h) *%interrupts*)) #x100 rom)))
          (%link '((:nop) (:jp #x150)) #x100 #x104 rom)
          (loop for a from #x134 to #x14F do (setf (aref rom a) 0))
          (%write-header rom (%game-title *game*))
          (let ((symbols nil))
            (maphash (lambda (k v) (push (cons k v) symbols)) *%symbols*)
            (%make-rom :title (%game-title *game*) :bytes rom :symbols (sort symbols (lambda (a b) (if (= (cdr a) (cdr b)) (string< (car a) (car b)) (< (cdr a) (cdr b)))))
                       :listing listing :code-size (- end #x150) :free (- #x8000 end) :ram-size (- ram-end #xC000))))))))

(defun write-rom (path &key (rom (build-rom)) (symbols t))
  "Write the current game (or ROM, made by BUILD-ROM) to the file PATH, a .gb file for any Game Boy emulator.  With SYMBOLS, the names
of routines and variables go to a .sym file beside it, which emulators' debuggers read.  Returns the ROM."
  (with-open-file (o path :direction :output :if-exists :supersede :if-does-not-exist :create)
    (write-sequence (%rom-bytes rom) o))
  (when symbols
    (with-open-file (o (make-pathname :type "sym" :defaults (pathname path)) :direction :output :if-exists :supersede :if-does-not-exist :create)
      (dolist (s (%rom-symbols rom))
        (format o "00:~(~4,'0X~) ~A~%" (cdr s) (car s)))))
  (format t "~&~A: ~D bytes of code and tables, ~D free; ~D bytes of variables~%" path (%rom-code-size rom) (%rom-free rom) (%rom-ram-size rom))
  rom)

(defun %operand-text (x)
  (cond ((integerp x) (format nil "$~(~2,'0X~)" x))
        ((stringp x) x)
        ((keywordp x) (string-downcase (symbol-name x)))
        ((eq (car x) :mem) (format nil "[~A]" (%operand-text (cadr x))))
        ((eq (car x) :frame) (format nil "~A:~D" (cadr x) (caddr x)))
        ((member (car x) '(:+ :-)) (format nil "~A~A~A" (%operand-text (cadr x)) (symbol-name (car x)) (%operand-text (caddr x))))
        ((member (car x) '(:lo :hi)) (format nil "~(~A~)(~A)" (car x) (%operand-text (cadr x))))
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
