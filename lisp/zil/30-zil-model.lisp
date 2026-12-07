;;;; 30-zil-model.lisp -- the ZIL Tool Kit: the definitions that make a game.
;;;;
;;;; Evaluating a ZIL program's top level records what it defines in a ZGAME: routines, objects and rooms, globals and
;;;; constants, tables, property defaults and patterns, syntax lines and vocabulary, TELL tokens, compilation flags.
;;;; Nothing is laid out yet; 35-zil-image.lisp turns the record into the game's memory and 40-zil-compile.lisp turns
;;;; the routines into Lisp.  Each defined name also gets a ZVAL association, as in ZILF, so MDL code can ask
;;;; <GETPROP name ZVAL>.

(in-package :cl)

(defstruct (zgame (:constructor %make-zgame))
  (version 3)                   ; the Z-machine version: 3 (ZIP), 4 (EZIP), 5 (XZIP), 6 (YZIP), 8
  (time-status nil)             ; <VERSION ZIP TIME>
  (routines nil)                ; ZROUTINEs, newest first
  (objects nil)                 ; ZOBJDEFs, newest first
  (globals nil)                 ; ZGLOBALs, newest first
  (constants nil)               ; atoms defined with CONSTANT, newest first
  (tables nil)                  ; every ZTABLE made, newest first
  (syntaxes nil)                ; ZSYNTAXes, newest first
  (synonyms nil)                ; (KIND ORIGINAL . SYNONYMS), newest first
  (directions nil)              ; the direction atoms, in order
  (buzzwords nil)               ; atoms
  (bit-synonyms nil)            ; (ALIAS . FLAG)
  (propdefs nil)                ; (ATOM DEFAULT . PATTERNS)
  (tell-tokens nil)             ; (TOKENS . OUTPUT-FORM), the most recent first
  (flags nil)                   ; compilation flags: (NAME-STRING . VALUE)
  (vocab (make-hash-table :test 'equal))  ; word text -> ZWORD
  (vocab-order nil)             ; ZWORDs, newest first
  (next-verb 255) (next-prep 255) (next-adj 255) (next-buzz 255)
  (replaced nil)                ; names given by REPLACE-DEFINITION / DELAY-DEFINITION
  (files nil)                   ; the files loaded (for USE and INSERT-FILE once)
  (packages nil)                ; the package names loaded
  (entry "GO")                  ; the routine that starts the game
  (directory nil))              ; the directory of the main file

(defstruct (zroutine (:constructor %make-zroutine (name act params body)))
  name act params body (where nil))
(defstruct (zobjdef (:constructor %make-zobjdef (name room-p props))) name room-p props)
(defstruct (zglobal (:constructor %make-zglobal (name value))) name value)
(defstruct (zsyntax (:constructor %make-zsyntax))
  verb (nobj 0) (special 0) prep1 prep2 find1 find2 opts1 opts2 action preaction action-name)
(defstruct (zword (:constructor %make-zword (text)))
  text (pos 0) (verb 0) (prep 0) (adj 0) (buzz 0) (dir nil) (first-bits 0))

(defvar *zil-game* nil "The game whose definitions are being read.")
(defun %zg ()
  (or *zil-game*
      (progn (setq *zil-game* (%make-zgame))
             ;; as in ZILF, the flags ZIP-OPTIONS sets exist from the start, false
             (dolist (f '("UNDO" "COLOR" "MOUSE" "DISPLAY" "SOUND" "IN-ZILCH"))
               (%zil-set-flag f +zfalse+))
             *zil-game*)))

(defun %zil-name-string (x)
  (cond ((zatom-p x) (zatom-name x)) ((stringp x) x) (t (zil-unparse x nil))))

;;; ---- parts of speech ------------------------------------------------------------------------------------------------

(defconstant +ps-verb-first+ 1) (defconstant +ps-adj-first+ 2) (defconstant +ps-dir-first+ 3)
(defconstant +ps-buzz+ 4) (defconstant +ps-prep+ 8) (defconstant +ps-dir+ 16) (defconstant +ps-adj+ 32)
(defconstant +ps-verb+ 64) (defconstant +ps-object+ 128)

(defun %zword-has (w bit) (logtest (zword-pos w) bit))

(defun %zil-should-set-first (w)
  (not (or (%zword-has w +ps-verb+) (%zword-has w +ps-adj+) (%zword-has w +ps-dir+) (%zword-has w +ps-buzz+)
           (%zword-has w +ps-prep+))))

(defun zil-word-constant-text (name)
  "The word a W? constant names: NAME, except that ZILF spells punctuation out (W?COMMA is the word \",\")."
  (let ((p (assoc name '(("COMMA" . ",") ("PERIOD" . ".") ("QUOTE" . "\"") ("APOSTROPHE" . "'")) :test #'string-equal)))
    (if p (cdr p) name)))

(defun zil-vocab-word (text)
  "The vocabulary word spelled TEXT (lowercased), made if new."
  (let* ((g (%zg)) (key (string-downcase text)))
    (or (gethash key (zgame-vocab g))
        (let ((w (%make-zword key)))
          (push w (zgame-vocab-order g))
          (setf (gethash key (zgame-vocab g)) w)))))

(defun zil-add-vocab (text part)
  "Give the word TEXT the part of speech PART (a +PS-...+ bit), numbering it for that part if new.  Returns the ZWORD."
  (let ((w (zil-vocab-word text)) (g (%zg)))
    (unless (%zword-has w part)
      (let ((first (cond ((= part +ps-verb+) (when (%zil-should-set-first w) +ps-verb-first+))
                         ((= part +ps-adj+) (when (and (< (zgame-version g) 4) (%zil-should-set-first w)) +ps-adj-first+))
                         ((= part +ps-dir+) (when (%zil-should-set-first w) +ps-dir-first+))
                         (t nil))))
        (cond ((= part +ps-verb+) (setf (zword-verb w) (zgame-next-verb g)) (decf (zgame-next-verb g)))
              ((= part +ps-prep+) (setf (zword-prep w) (zgame-next-prep g)) (decf (zgame-next-prep g)))
              ((= part +ps-adj+) (setf (zword-adj w) (zgame-next-adj g)) (decf (zgame-next-adj g)))
              ((= part +ps-buzz+) (setf (zword-buzz w) (zgame-next-buzz g)) (decf (zgame-next-buzz g))))
        (when (member part (list +ps-prep+ +ps-buzz+)) (setf (zword-first-bits w) 0))
        (setf (zword-pos w) (logior (zword-pos w) part))
        (when first (when (= (zword-first-bits w) 0) (setf (zword-first-bits w) first)))))
    w))

(defun %zil-merge-word (dest src)
  "Make the word DEST a synonym of SRC: it gets SRC's parts of speech and their values."
  (let ((first 0) (no-first nil) (g (%zg)))
    (when (and (%zword-has src +ps-verb+) (not (%zword-has dest +ps-verb+)))
      (setf (zword-verb dest) (zword-verb src)) (when (%zil-should-set-first dest) (setq first +ps-verb-first+)))
    (when (and (%zword-has src +ps-prep+) (not (%zword-has dest +ps-prep+)))
      (setf (zword-prep dest) (zword-prep src)) (setq no-first t))
    (when (and (%zword-has src +ps-adj+) (not (%zword-has dest +ps-adj+)))
      (setf (zword-adj dest) (zword-adj src))
      (when (and (< (zgame-version g) 4) (= first 0) (%zil-should-set-first dest)) (setq first +ps-adj-first+)))
    (when (and (%zword-has src +ps-dir+) (not (%zword-has dest +ps-dir+)))
      (setf (zword-dir dest) (or (zword-dir src) (zword-text src)))
      (when (and (= first 0) (%zil-should-set-first dest)) (setq first +ps-dir-first+)))
    (when (and (%zword-has src +ps-buzz+) (not (%zword-has dest +ps-buzz+)))
      (setf (zword-buzz dest) (zword-buzz src)) (setq no-first t))
    (setf (zword-pos dest) (logior (zword-pos dest) (zword-pos src)))
    (cond (no-first (setf (zword-first-bits dest) 0))
          ((/= first 0) (setf (zword-first-bits dest) first)))))

;;; ---- the definitions ----------------------------------------------------------------------------------------------------

(defvar +za-zval+ (zil-atom "ZVAL"))

(defun %zil-define-zval (name value)
  (zil-funcall-subr "PUTPROP" name +za-zval+ value))

(defun zil-funcall-subr (name &rest args)
  "Call the SUBR called NAME with ARGS."
  (apply (zsubr-fn (zatom-gval (zil-atom name))) args))

(defvar *zil-redefine* nil)

(def-zfsubr "ROUTINE" (args)
  (let* ((name (pop args)) (act (when (zatom-p (first args)) (pop args))) (params (pop args))
         (g (%zg)) (old (find name (zgame-routines g) :key #'zroutine-name)))
    (unless (zatom-p name) (%zil-error "ROUTINE: a name expected, not ~A" (zil-unparse name)))
    (unless (listp params) (%zil-error "ROUTINE ~A: a parameter list expected" (zatom-name name)))
    (let ((r (or old (car (push (%make-zroutine name act params args) (zgame-routines g))))))
      (setf (zroutine-act r) act (zroutine-params r) params (zroutine-body r) args (zroutine-where r) *zil-where*)
      (%zil-define-zval name (%zobj +za-routine+ (list name params)))
      name)))

(defun %zil-define-object (args room-p)
  (let* ((name (pop args)) (g (%zg)) (old (find name (zgame-objects g) :key #'zobjdef-name)))
    (unless (zatom-p name) (%zil-error "OBJECT: a name expected, not ~A" (zil-unparse name)))
    (let ((props (mapcan (lambda (p)
                           (cond ((consp p) (list (copy-list p)))
                                 ((zil-splice-p p) (copy-list (zobj-value p)))
                                 ((null p) nil)
                                 (t (%zil-error "OBJECT ~A: a property list expected, not ~A" (zatom-name name) (zil-unparse p)))))
                         args)))
      (if old
          (setf (zobjdef-props old) props (zobjdef-room-p old) room-p)
          (push (%make-zobjdef name room-p props) (zgame-objects g)))
      (%zil-define-zval name (%zobj +za-object+ (list name)))
      name)))

(def-zfsubr "OBJECT" (args) (%zil-define-object (%zil-eval-object-args args) nil))
(def-zfsubr "ROOM" (args) (%zil-define-object (%zil-eval-object-args args) t))

(defun %zil-eval-object-args (args)
  "An OBJECT's arguments: the name, then property lists as written (a %<...> was already evaluated by the reader); a
FORM among them is evaluated, which lets a macro supply properties."
  (cons (first args) (mapcar (lambda (p) (if (zil-form-p p) (zil-eval p) p)) (rest args))))

(def-zsubr "GLOBAL" (name &optional (value +zfalse+) &rest decl)
  (declare (ignore decl))
  (let* ((g (%zg)) (old (find name (zgame-globals g) :key #'zglobal-name)))
    (if old (setf (zglobal-value old) value) (push (%make-zglobal name value) (zgame-globals g)))
    (%zil-define-zval name (%zobj +za-zil-global+ (list name)))
    (zil-setg name (%zobj +za-zil-global+ (list name)))
    name))

(def-zsubr ("CONSTANT" "MSETG") (name value)
  (let ((g (%zg)))
    (unless (member name (zgame-constants g)) (push name (zgame-constants g)))
    (when (ztable-p value) (unless (ztable-name value) (setf (ztable-name value) name)))
    (%zil-define-zval name (%zobj +za-constant+ (list name value)))
    (zil-setg name value)
    name))

(def-zfsubr "PROPDEF" (args)
  (let ((g (%zg)) (name (first args)) (default (zil-eval (second args))) (patterns (cddr args)))
    (setf (zgame-propdefs g) (cons (list* name default patterns) (remove name (zgame-propdefs g) :key #'first)))
    name))

(def-zsubr "BIT-SYNONYM" (flag &rest aliases)
  (let* ((g (%zg)) (target (or (cdr (assoc flag (zgame-bit-synonyms g))) flag)))
    (dolist (a aliases) (unless (assoc a (zgame-bit-synonyms g)) (push (cons a target) (zgame-bit-synonyms g))))
    flag))

(def-zsubr "DIRECTIONS" (&rest dirs)
  (let ((g (%zg)))
    (setf (zgame-directions g) dirs)
    (dolist (d dirs) (zil-add-vocab (%zil-name-string d) +ps-dir+))
    +za-t+))

(def-zsubr "BUZZ" (&rest words)
  (let ((g (%zg)))
    (dolist (w words) (push w (zgame-buzzwords g)) (zil-add-vocab (%zil-name-string w) +ps-buzz+))
    +za-t+))

(defun %zil-synonym (kind original synonyms)
  (push (list* kind original synonyms) (zgame-synonyms (%zg)))
  original)

(def-zsubr "SYNONYM" (o &rest s) (%zil-synonym :plain o s))
(def-zsubr "VERB-SYNONYM" (o &rest s) (%zil-synonym :verb o s))
(def-zsubr "PREP-SYNONYM" (o &rest s) (%zil-synonym :prep o s))
(def-zsubr "ADJ-SYNONYM" (o &rest s) (%zil-synonym :adj o s))
(def-zsubr "DIR-SYNONYM" (o &rest s) (%zil-synonym :dir o s))

(defun %zil-part-of-speech (name)
  (let ((n (string-upcase (%zil-name-string name))))
    (cond ((member n '("ADJ" "ADJECTIVE") :test #'string=) +ps-adj+)
          ((member n '("NOUN" "OBJECT") :test #'string=) +ps-object+)
          ((string= n "VERB") +ps-verb+)
          ((member n '("PREP" "PREPOSITION") :test #'string=) +ps-prep+)
          ((member n '("DIR" "DIRECTION") :test #'string=) +ps-dir+)
          ((member n '("BUZZ" "BUZZ-WORD") :test #'string=) +ps-buzz+)
          (t (%zil-error "VOC: unknown part of speech ~A" n)))))

(def-zsubr "VOC" (text &optional part)
  "A vocabulary word, as a value for a property or table: <VOC \"word\" part-of-speech>."
  (let ((s (%zil-name-string text)))
    (if part (zil-add-vocab s (%zil-part-of-speech part)) (zil-vocab-word s))
    (%zobj +za-voc+ (string-downcase s))))

;;; <SYNTAX verb [prep] OBJECT [(FIND flag)] [(scope...)] [prep OBJECT ...] = action [preaction [name]]>
(defun %zil-global-fix (name default)
  (let ((v (zatom-gval (zil-atom name)))) (if (integerp v) v default)))

(defun %zil-scope-bits (opts)
  "The scope byte for the option list OPTS (NIL for none given): the original bits, or NEW-SFLAGS when the library set it."
  (let ((new (zatom-gval (zil-atom "NEW-SFLAGS"))))
    (if (not (%zil-vector-p new))
        (if (null opts) 240
            (let ((r 0))
              (dolist (o opts r)
                (let ((n (%zil-name-string o)))
                  (setq r (logior r (cond ((string= n "HAVE") 2) ((string= n "MANY") 4) ((string= n "TAKE") 8)
                                          ((string= n "ON-GROUND") 16) ((string= n "IN-ROOM") 32)
                                          ((string= n "CARRIED") 64) ((string= n "HELD") 128) (t 0))))))))
        (let* ((default (%zil-global-fix "SEARCH-ALL" 240)) (res default) (cleared nil))
          (if (null opts)
              default
              (progn
                (dolist (o opts res)
                  (let ((n (%zil-name-string o)) (additive nil) (val -1))
                    (cond ((string= n "HAVE") (setq val (%zil-global-fix "SEARCH-MUST-HAVE" 0) additive t))
                          ((string= n "TAKE") (setq val (%zil-global-fix "SEARCH-DO-TAKE" 0) additive t))
                          ((string= n "MANY") (setq val (%zil-global-fix "SEARCH-MANY" 0) additive t))
                          (t (loop for i from 0 below (1- (length new)) by 2
                                   when (string= (%zil-name-string (aref new i)) n)
                                     do (let ((v (aref new (1+ i))))
                                          (when (and (consp v) (string= (%zil-name-string (first v)) "+"))
                                            (setq additive t v (second v)))
                                          (when (integerp v) (setq val v))
                                          (return)))))
                    (when (>= val 0)
                      (unless (or cleared additive) (setq cleared t res (logandc2 res default)))
                      (setq res (logior res val)))))))))))

(def-zfsubr "SYNTAX" (args)
  (let* ((verb (pop args)) (s (%make-zsyntax :verb verb)) (prep nil) (default (%zil-scope-bits nil)))
    (unless (zatom-p verb) (%zil-error "SYNTAX: a verb expected, not ~A" (zil-unparse verb)))
    (zil-add-vocab (zatom-name verb) +ps-verb+)
    (setf (zsyntax-opts1 s) default (zsyntax-opts2 s) default)
    (loop while (and args (not (and (zatom-p (first args)) (string= (zatom-name (first args)) "="))))
          do (let ((a (pop args)))
               (cond ((and (zatom-p a) (member (zatom-name a) '("OBJECT" "TOPIC") :test #'string=))
                      (incf (zsyntax-nobj s))
                      (when (string= (zatom-name a) "TOPIC")
                        (incf (zsyntax-special s) (if (= (zsyntax-nobj s) 1) 4 16)))
                      (if (= (zsyntax-nobj s) 1) (setf (zsyntax-prep1 s) prep) (setf (zsyntax-prep2 s) prep))
                      (setq prep nil))
                     ((and (consp a) (= (zsyntax-nobj s) 0))
                      (unless (and (zatom-p (first a))
                                   (member (zatom-name (first a)) '("FIND" "TAKE" "HAVE" "MANY" "HELD" "CARRIED" "ON-GROUND" "IN-ROOM")
                                           :test #'string=))
                        (%zil-synonym :verb verb a)))
                     ((consp a)
                      (if (and (zatom-p (first a)) (string= (zatom-name (first a)) "FIND"))
                          (if (<= (zsyntax-nobj s) 1) (setf (zsyntax-find1 s) (second a)) (setf (zsyntax-find2 s) (second a)))
                          (let ((bits (%zil-scope-bits a)))
                            (if (<= (zsyntax-nobj s) 1) (setf (zsyntax-opts1 s) bits) (setf (zsyntax-opts2 s) bits)))))
                     ((zatom-p a) (setq prep a) (zil-add-vocab (zatom-name a) +ps-prep+))
                     (t (%zil-error "SYNTAX ~A: unexpected ~A" (zatom-name verb) (zil-unparse a))))))
    (when (logtest (zsyntax-special s) 4) (setf (zsyntax-find1 s) nil (zsyntax-opts1 s) 0))
    (when (logtest (zsyntax-special s) 16) (setf (zsyntax-find2 s) nil (zsyntax-opts2 s) 0))
    (pop args)                                                    ; the =
    (let ((action (pop args)))
      (unless (zatom-p action) (%zil-error "SYNTAX ~A: an action routine expected after =" (zatom-name verb)))
      (setf (zsyntax-action s) action)
      (let ((pre (pop args)))
        (when (zatom-p pre) (setf (zsyntax-preaction s) pre)))
      (let ((name (pop args)))
        (when (zatom-p name) (setf (zsyntax-action-name s) name))))
    (push s (zgame-syntaxes (%zg)))
    verb))

;;; ---- TELL tokens -------------------------------------------------------------------------------------------------------

(defun %zil-parse-tell-tokens (args)
  "Read ADD-TELL-TOKENS arguments: token specs (atoms, lists of atoms, *, *:DECL, ,X and .X) each followed by an output
FORM. A ,X or .X is a FORM too, but a token: it matches the same form written in a TELL."
  (let ((out nil) (tokens nil))
    (dolist (a args)
      (if (and (zil-form-p a) (not (member (let ((h (first (zobj-value a)))) (and (zatom-p h) (zatom-name h))) '("GVAL" "LVAL") :test #'equal)))
          (progn (push (cons (nreverse tokens) a) out) (setq tokens nil))
          (push a tokens)))
    (nreverse out)))

(def-zfsubr "ADD-TELL-TOKENS" (args)
  (let ((g (%zg)))
    (setf (zgame-tell-tokens g) (append (%zil-parse-tell-tokens args) (zgame-tell-tokens g)))
    +za-t+))
(def-zfsubr "TELL-TOKENS" (args)
  (setf (zgame-tell-tokens (%zg)) (%zil-parse-tell-tokens args))
  +za-t+)

(defun %zil-default-tell-tokens ()
  (%zil-parse-tell-tokens (zil-read-from-string "(CR CRLF) <CRLF> D * <PRINTD .X> N * <PRINTN .X> C * <PRINTC .X> B * <PRINTB .X>")))

;;; ---- the version, compilation flags, conditional code ------------------------------------------------------------------

(defun %zil-parse-version (x)
  (let ((n (if (integerp x) x (%zil-name-string x))))
    (cond ((integerp n) (if (<= 1 n 8) n (%zil-error "VERSION: no version ~D" n)))
          ((string= n "ZIP") 3) ((string= n "EZIP") 4) ((string= n "XZIP") 5) ((string= n "YZIP") 6)
          ((string= n "GLULX") (%zil-error "VERSION: Glulx is not supported; use ZIP, EZIP, XZIP or a number"))
          (t (%zil-error "VERSION: unknown version ~A" n)))))

(defun %zil-set-version (v)
  (setf (zgame-version (%zg)) v)
  (zil-setg (zil-atom "PLUS-MODE") (zil-bool (> v 3))))

(def-zsubr "VERSION" (v &optional time)
  (%zil-set-version (%zil-parse-version v))
  (when (and time (string= (%zil-name-string time) "TIME")) (setf (zgame-time-status (%zg)) t))
  (zgame-version (%zg)))

(def-zsubr "CHECK-VERSION?" (v) (zil-bool (= (%zil-parse-version v) (zgame-version (%zg)))))

(defun %zil-version-clause-p (spec)
  "True when the VERSION? clause head SPEC names the game's version (or is ELSE/T)."
  (let ((v (zgame-version (%zg))))
    (cond ((integerp spec) (= spec v))
          ((zatom-p spec)
           (let ((n (zatom-name spec)))
             (cond ((member n '("ELSE" "T") :test #'string=) t)
                   ((string= n "GLULX") nil)
                   (t (= (%zil-parse-version spec) v)))))
          (t nil))))

(defun zil-version-clause (clauses)
  "The body of the first VERSION? clause that applies, and whether there was one."
  (dolist (c clauses (values nil nil))
    (when (and (consp c) (%zil-version-clause-p (first c))) (return (values (rest c) t)))))

(def-zfsubr "VERSION?" (clauses)
  (multiple-value-bind (body found) (zil-version-clause clauses)
    (if found (if body (%zil-progn body) +za-t+) +zfalse+)))

(defun %zil-flag-value (name)
  (cdr (assoc (%zil-name-string name) (zgame-flags (%zg)) :test #'string=)))

(defun zil-ifflag-clause (clauses)
  "The body of the first IFFLAG clause whose flag is on, and whether there was one."
  (dolist (c clauses (values nil nil))
    (when (consp c)
      (let* ((f (first c))
             (on (cond ((and (zatom-p f) (member (zatom-name f) '("ELSE" "T") :test #'string=)) t)
                       ((or (zatom-p f) (stringp f))
                        (let ((cell (assoc (%zil-name-string f) (zgame-flags (%zg)) :test #'string=)))
                          (and cell (zil-true-p (cdr cell)))))
                       ((zil-form-p f) (zil-true-p (zil-eval f)))
                       (t nil))))
        (when on (return (values (rest c) t)))))))

(def-zfsubr "IFFLAG" (clauses)
  (multiple-value-bind (body found) (zil-ifflag-clause clauses)
    (if found (if body (%zil-progn body) +za-t+) +zfalse+)))

(defun %zil-define-flag-macros (name)
  (dolist (spec (list (list "IF-" "(~A !.A)") (list "IFN-" "(~A) (ELSE !.A)")))
    (let ((text (format nil "#MACRO (#FUNCTION ((\"ARGS\" A) <FORM IFFLAG ~A>))"
                        (format nil (second spec) (%zil-atom-text (zil-atom name))))))
      (zil-setg (zil-atom (concatenate 'string (first spec) name)) (zil-read-one text)))))

(defun %zil-set-flag (name value)
  (let* ((g (%zg)) (n (%zil-name-string name)) (cell (assoc n (zgame-flags g) :test #'string=)))
    (if cell (setf (cdr cell) value) (push (cons n value) (zgame-flags g)))
    (%zil-define-flag-macros n)
    name))

(def-zsubr "COMPILATION-FLAG" (name &optional (value +za-t+)) (%zil-set-flag name value))
(def-zsubr "COMPILATION-FLAG-DEFAULT" (name value)
  (unless (assoc (%zil-name-string name) (zgame-flags (%zg)) :test #'string=) (%zil-set-flag name value))
  name)
(def-zsubr "COMPILATION-FLAG-VALUE" (name)
  (let ((cell (assoc (%zil-name-string name) (zgame-flags (%zg)) :test #'string=)))
    (if cell (cdr cell) (%zil-error "COMPILATION-FLAG-VALUE: no flag ~A" (%zil-name-string name)))))

;;; DEFAULT-DEFINITION, REPLACE-DEFINITION and DELAY-DEFINITION let a game replace a library routine.
(def-zfsubr "DEFAULT-DEFINITION" (args)
  (let ((name (pop args)))
    (unless (member name (zgame-replaced (%zg))) (%zil-progn args))
    name))
(def-zfsubr "REPLACE-DEFINITION" (args)
  (let ((name (pop args)))
    (pushnew name (zgame-replaced (%zg)))
    (let ((*zil-redefine* t)) (%zil-progn args))
    name))
(def-zsubr "DELAY-DEFINITION" (name) (pushnew name (zgame-replaced (%zg))) name)

(def-zsubr "ZIP-OPTIONS" (&rest options) (dolist (o options) (%zil-set-flag o +za-t+)) +za-t+)

(def-zsubr "ZSTART" (name) (setf (zgame-entry (%zg)) (zatom-name name)) name)

;;; ---- tables -------------------------------------------------------------------------------------------------------------
;;; A table at compile time is a ZTABLE: its elements and how each is stored.  Element kinds: :WORD, :BYTE, or :STRING
;;; for a string written as its characters (the STRING flag).

(defun %zil-table-flags (flags)
  (let ((r nil))
    (dolist (f flags r)
      (let ((n (%zil-name-string f)))
        (cond ((member n '("BYTE" "WORD" "PURE" "LENGTH" "STRING" "LEXV" "KERNEL" "TEMP-TABLE" "SEGMENT" "PARSER-TABLE")
                       :test #'string=)
               (push (intern n :keyword) r))
              ((string= n "PATTERN") (push :pattern r))
              (t nil))))))

(defun %zil-element-kind (v byte-default)
  (cond ((zil-type-is v +za-byte+) :byte)
        ((zil-type-is v +za-word+) :word)
        (byte-default :byte)
        (t :word)))

(defun %zil-element-value (v) (if (or (zil-type-is v +za-byte+) (zil-type-is v +za-word+)) (zobj-value v) v))

(defun zil-make-table (flags values &key pure length)
  "A ZTABLE of VALUES with the table FLAGS (keywords); PURE and LENGTH add those flags (PTABLE, LTABLE)."
  (let* ((byte-p (or (member :byte flags) (member :string flags)))
         (string-p (member :string flags))
         (elems nil) (kinds nil))
    (dolist (v values)
      (if (and string-p (stringp v))
          (loop for c across v do (push (char-code c) elems) (push :byte kinds))
          (progn (push (%zil-element-value v) elems) (push (%zil-element-kind v byte-p) kinds))))
    (setq elems (nreverse elems) kinds (nreverse kinds))
    (when (or length (member :length flags))
      (push (length elems) elems) (push (if byte-p :byte :word) kinds))
    (let ((tb (%make-ztable :elements (coerce elems 'simple-vector) :kinds (coerce kinds 'simple-vector)
                            :byte-p (and byte-p t) :pure-p (or pure (and (member :pure flags) t))
                            :string-p (and string-p t))))
      (unless (member :temp-table flags) (push tb (zgame-tables (%zg))))
      tb)))

(defun %zil-split-table-args (args)
  (if (and args (listp (first args)) (first args)) (values (%zil-table-flags (first args)) (rest args))
      (values nil args)))

(def-zsubr "TABLE" (&rest args) (multiple-value-bind (f v) (%zil-split-table-args args) (zil-make-table f v)))
(def-zsubr "LTABLE" (&rest args) (multiple-value-bind (f v) (%zil-split-table-args args) (zil-make-table f v :length t)))
(def-zsubr "PTABLE" (&rest args) (multiple-value-bind (f v) (%zil-split-table-args args) (zil-make-table f v :pure t)))
(def-zsubr "PLTABLE" (&rest args) (multiple-value-bind (f v) (%zil-split-table-args args) (zil-make-table f v :pure t :length t)))

(def-zsubr "ITABLE" (&rest args)
  (let ((spec nil) (count nil) (flags nil))
    (when (and (zatom-p (first args)) (member (zatom-name (first args)) '("NONE" "BYTE" "WORD") :test #'string=))
      (setq spec (intern (zatom-name (pop args)) :keyword)))
    (setq count (pop args))
    (unless (integerp count) (%zil-error "ITABLE: a count expected, not ~A" (zil-unparse count)))
    (when (and args (listp (first args)) (first args)) (setq flags (%zil-table-flags (pop args))))
    (when (eq spec :byte) (push :byte flags) (push :length flags))
    (when (eq spec :word) (push :length flags))
    (let* ((defaults (or args (list 0)))
           (lexv (member :lexv flags))
           (values (loop repeat count append (copy-list defaults))))
      (if lexv
          (let* ((recs (loop repeat count
                             append (list (%zobj +za-word+ (%zil-element-value (or (nth 0 args) 0)))
                                          (%zobj +za-byte+ (%zil-element-value (or (nth 1 args) 0)))
                                          (%zobj +za-byte+ (%zil-element-value (or (nth 2 args) 0))))))
                 (tb (zil-make-table (remove :length (remove :lexv flags))
                                     (list* (%zobj +za-byte+ count) (%zobj +za-byte+ 0) recs))))
            (setf (ztable-lexv-p tb) t) tb)
          (zil-make-table flags values)))))

(def-zsubr "BYTE" (n) (%zobj +za-byte+ n))
(def-zsubr "WORD" (n) (%zobj +za-word+ n))

(defun %zil-table-arg (tb who) (if (ztable-p tb) tb (%zil-error "~A: a table expected, not ~A" who (zil-unparse tb))))

(defun %zil-kind-size (k) (case k (:byte 1) (:skip 0) (t 2)))

(defun %zil-table-byte-offset-index (tb offset)
  "The element of the table TB that starts at byte OFFSET."
  (let ((pos 0))
    (dotimes (i (length (ztable-elements tb)) (%zil-error "no element at byte offset ~D of a table" offset))
      (when (and (= pos offset) (not (eq (aref (ztable-kinds tb) i) :skip))) (return i))
      (incf pos (%zil-kind-size (aref (ztable-kinds tb) i))))))

;;; A table's elements need not be the size they are read or written as: a word written over two bytes makes the first a
;;; word and the second :SKIP (no bytes of its own), so that a value known only once memory is laid out (a table, an
;;; object) can be stored there; a byte written into a word splits it.
(defun %zil-table-get (tb offset size)
  (let* ((i (%zil-table-byte-offset-index tb offset)) (e (ztable-elements tb)) (k (ztable-kinds tb)))
    (cond ((= (%zil-kind-size (aref k i)) size) (aref e i))
          ((= size 2) (let ((hi (aref e i)) (lo (aref e (%zil-table-byte-offset-index tb (1+ offset)))))
                        (if (and (integerp hi) (integerp lo)) (%zs (logior (ash (logand hi #xFF) 8) (logand lo #xFF)))
                            (%zil-error "a word read over two bytes of a table that are not numbers"))))
          (t (let ((w (aref e i))) (if (integerp w) (ash (logand w #xFFFF) -8)
                                       (%zil-error "a byte read from a word of a table that is not a number")))))))

(defun %zil-table-put (tb offset size v)
  (let* ((i (%zil-table-byte-offset-index tb offset)) (e (ztable-elements tb)) (k (ztable-kinds tb)))
    (cond ((= (%zil-kind-size (aref k i)) size) (setf (aref e i) v))
          ((= size 2)
           (let ((j (%zil-table-byte-offset-index tb (1+ offset))))
             (unless (= j (1+ i)) (%zil-error "a word written over two bytes of a table that are not next to each other"))
             (setf (aref e i) v (aref k i) :word (aref e j) 0 (aref k j) :skip)))
          (t ;; a byte into a word: the word becomes two bytes, using the :SKIP slot after it if there is one
           (let ((w (aref e i)) (j (1+ i)))
             (unless (integerp w) (%zil-error "a byte written into a word of a table that is not a number"))
             (unless (and (< j (length k)) (eq (aref k j) :skip))
               (%zil-error "a byte written into a word of a table"))
             (setf (aref k i) :byte (aref e i) (ash (logand w #xFFFF) -8) (aref k j) :byte (aref e j) (logand w #xFF))
             (setf (aref e i) v))))
    v))

(def-zsubr "ZGET" (tb i) (%zil-table-get (%zil-table-arg tb "ZGET") (* 2 i) 2))
(def-zsubr "ZPUT" (tb i v) (%zil-table-put (%zil-table-arg tb "ZPUT") (* 2 i) 2 v))
(def-zsubr "GETB" (tb i) (%zil-table-get (%zil-table-arg tb "GETB") i 1))
(def-zsubr "PUTB" (tb i v) (%zil-table-put (%zil-table-arg tb "PUTB") i 1 v))
(def-zsubr "ZREST" (tb n)
  (let* ((tb (%zil-table-arg tb "ZREST")) (i (%zil-table-byte-offset-index tb n)))
    (%make-ztable :elements (subseq (ztable-elements tb) i) :kinds (subseq (ztable-kinds tb) i)
                  :byte-p (ztable-byte-p tb) :pure-p (ztable-pure-p tb))))
(def-zsubr "ZLENGTH" (tb) (length (ztable-elements (%zil-table-arg tb "ZLENGTH"))))

;;; ---- files, packages ------------------------------------------------------------------------------------------------

(defvar *zil-include-path* nil "Directories searched by INSERT-FILE and USE, after the directory of the file being read.")
(defvar *zil-library-files* nil "The ZIL library (zillib) built into the system: an alist of (NAME . TEXT).")
(defvar *zil-current-directory* nil "The directory of the file being read.")

(defun %zil-dir-of (path)
  (let ((p (position #\/ path :from-end t))) (if p (subseq path 0 (1+ p)) "")))

(defun %zil-find-file (name)
  "The path of the ZIL source NAME (tried as given and with .zil and .mud), or (:LIBRARY . NAME) for a library file."
  (let* ((base (string-downcase name))
         (names (if (find #\. name) (list name base)
                    (list (concatenate 'string base ".zil") (concatenate 'string base ".mud")
                          (concatenate 'string name ".zil") (concatenate 'string name ".ZIL")))))
    (dolist (dir (cons *zil-current-directory* *zil-include-path*))
      (when dir
        (dolist (n names)
          (let ((p (concatenate 'string dir (if (or (= (length dir) 0) (char= (char dir (1- (length dir))) #\/)) "" "/") n)))
            (when (probe-file p) (return-from %zil-find-file p))))))
    (let ((lib (some (lambda (n) (assoc n *zil-library-files* :test #'string=)) names)))
      (when lib (cons :library (car lib))))))

(defun zil-load-text (text file)
  "Read and evaluate, one object at a time, the ZIL source TEXT (from FILE, for messages)."
  (let ((r (%make-zreader text file)))
    (loop
      (let ((x (let ((*zil-where* (list file (zreader-line r)))) (%zr-read r))))
        (cond ((eq x '%eof) (return))
              ((eq x '%none))
              (t (let ((*zil-where* (list file (zreader-line r)))) (zil-eval x))))))
    t))

(defun zil-load-file (where)
  "Load the ZIL file WHERE: a path, or (:LIBRARY . NAME) for a file of the built-in library."
  (if (consp where)
      (let ((*zil-current-directory* nil))
        (zil-load-text (cdr (assoc (cdr where) *zil-library-files* :test #'string=)) (cdr where)))
      (let ((*zil-current-directory* (%zil-dir-of where)))
        (zil-load-text (%zil-file-text where) where))))

(defun %zil-insert (name once)
  (let ((where (%zil-find-file (%zil-name-string name))) (g (%zg)))
    (unless where (%zil-error "can't find the file ~A" (%zil-name-string name)))
    (let ((key (if (consp where) (cdr where) where)))
      (unless (and once (member key (zgame-files g) :test #'string=))
        (push key (zgame-files g))
        (zil-load-file where)))
    +za-t+))

(def-zsubr ("INSERT-FILE" "FLOAD" "XFLOAD") (name &rest more) (declare (ignore more)) (%zil-insert name nil))

(defvar *zil-builtin-packages* '("READER-MACROS" "ZILF" "NEWSTRUC" "ZIL"))

(def-zsubr ("USE" "INCLUDE" "USE-WHEN" "INCLUDE-WHEN") (&rest names)
  (dolist (n names +za-t+)
    (let ((s (%zil-name-string n)))
      (unless (or (member s *zil-builtin-packages* :test #'string-equal)
                  (member s (zgame-packages (%zg)) :test #'string-equal)
                  (not (stringp n)))
        (push s (zgame-packages (%zg)))
        (%zil-insert s t)))))

(def-zsubr ("PACKAGE" "ZPACKAGE" "ZZPACKAGE" "DEFINITIONS" "ZSECTION" "ZZSECTION") (name &rest more)
  (declare (ignore more))
  (pushnew (%zil-name-string name) (zgame-packages (%zg)) :test #'string-equal)
  name)
(def-zsubr ("ENDPACKAGE" "END-DEFINITIONS" "ENDSECTION" "ENDBLOCK") () +za-t+)
(def-zsubr ("ENTRY" "RENTRY") (&rest atoms) (declare (ignore atoms)) +za-t+)
(def-zsubr "BLOCK" (&rest x) (declare (ignore x)) +za-t+)
(def-zsubr "COMPILING?" (&rest x) (declare (ignore x)) +za-t+)
