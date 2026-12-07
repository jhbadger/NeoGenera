;;;; 45-zil-image.lisp -- the ZIL Tool Kit: laying out the game's memory and linking its routines.
;;;;
;;;; Building a game: run the library's pre-compile hooks, apply PROPSPECs, number the globals and routines, translate the
;;;; routines (40-zil-compile.lisp), number the objects, flags and properties, build the vocabulary and the syntax tables,
;;;; lay out memory as a Z-machine would have it (header, object table, property tables, tables, the verb and action
;;;; tables, the dictionary), then replace each placeholder in the translated routines by its value and compile them.
;;;;
;;;; The formats are the ones ZILF produces and zillib's parser reads: objects and properties in the standard layout for
;;;; the version, a dictionary entry of the encoded word and three bytes (parts of speech, two values), a verb's syntax
;;;; lines as 8-byte records reached through VERBS, and ACTIONS / PREACTIONS / PREPOSITIONS.

(in-package :cl)

(defstruct (zlink (:constructor %make-zlink (game)))
  game (version 3)
  (objects nil)                 ; ZOBJDEFs by number (vector, index 0 unused)
  (flags nil)                   ; flag atoms in registration order
  (props nil)                   ; property atoms in registration order
  (actions nil)                 ; (CONSTANT-NAME ROUTINE-ATOM PREACTION-ATOM) in V? order
  (strings (make-hash-table :test 'equal)) (string-list nil) (string-count 0)
  (addresses nil)               ; filled while laying out: things -> addresses
  (word-addr (make-hash-table :test 'equal))
  (vtbl 0) (atbl 0) (patbl 0) (prtbl 0) (dict 0)
  (routines nil))               ; ZROUTINEs by index (vector)

(defvar *zlink* nil)

(defun %zl-max-props () (if (< (zlink-version *zlink*) 4) 31 63))
(defun %zl-max-flags () (if (< (zlink-version *zlink*) 4) 32 48))

(defvar *zl-where* nil "What the linker is laying out or resolving (\"the object FOO\"), for its error messages.")

(defun %zl-error (fmt &rest args)
  (error 'zil-error :text (format nil "~?~@[ (in ~A)~]" fmt args *zl-where*)))

;;; ---- before translation --------------------------------------------------------------------------------------------

(defun %zl-run-hooks ()
  (let ((hook (zil-find-atom "PRE-COMPILE!-HOOKS!-ZILF")))
    (when (and hook (zil-gassigned-p hook)) (let ((*zenv* nil)) (zil-apply (zatom-gval hook) nil)))))

(defun %zl-flatten-splices (values)
  (mapcan (lambda (v) (if (zil-splice-p v) (copy-list (zobj-value v)) (list v))) values))

(defun %zl-apply-propspecs (game)
  (let ((propspec (zil-atom "PROPSPEC")))
    (dolist (o (zgame-objects game))
      (setf (zobjdef-props o)
            (mapcar (lambda (p)
                      (let* ((p (cons (first p) (%zl-flatten-splices (rest p))))
                             (spec (and (zatom-p (first p)) (zil-getprop (first p) propspec))))
                        (when (zatom-p spec) (setq spec (zatom-gval spec)))
                        (if (and spec (not (zil-false-p spec)) (zil-applicable-p spec))
                            (let ((r (let ((*zenv* nil)) (zil-apply spec (list p)))))
                              (unless (and (consp r) (rest r))
                                (%zl-error "the PROPSPEC for ~A of ~A gave ~A" (zatom-name (first p)) (zatom-name (zobjdef-name o)) (zil-unparse r)))
                              (cons (first p) (%zl-flatten-splices (rest r))))
                            p)))
                    (zobjdef-props o)))
      ;; A FORM still among the values is evaluated now, before memory is laid out, so the tables it makes are laid out
      ;; too: The Lurking Horror's (THINGS <PSEUDO ...>) makes a PLTABLE.
      (setf (zobjdef-props o)
            (mapcar (lambda (p) (if (consp p) (cons (first p) (%zl-flatten-splices (mapcar #'%zl-eval-property-value (rest p)))) p))
                    (zobjdef-props o))))))

(defun %zl-eval-property-value (v)
  (if (and (zil-form-p v) (zobj-value v)
           (not (and (zatom-p (first (zobj-value v)))
                     (member (zatom-name (first (zobj-value v))) '("GVAL" "LVAL" "QUOTE") :test #'string=))))
      (let ((*zenv* nil)) (zil-eval v))
      v))

(defun %zl-number-globals (game)
  (let* ((globals (reverse (zgame-globals game)))
         (first-three (when (< (zgame-version game) 4)
                        (remove nil (mapcar (lambda (n) (find n globals :key (lambda (g) (zatom-name (zglobal-name g))) :test #'string=))
                                            '("HERE" "SCORE" "MOVES")))))
         (ordered (append first-three (remove-if (lambda (g) (member g first-three)) globals))))
    (when (> (length ordered) 240) (%zl-error "too many global variables (~D; at most 240)" (length ordered)))
    (loop for g in ordered for i from 0 do (setf (zatom-zil-get (zglobal-name g) :global-index) i))
    (coerce ordered 'simple-vector)))

(defun %zl-number-routines (game)
  (let ((rs (coerce (reverse (zgame-routines game)) 'simple-vector)))
    (loop for r across rs for i from 0 do (setf (zatom-zil-get (zroutine-name r) :routine-index) i))
    rs))

;;; ---- objects, flags, properties ------------------------------------------------------------------------------------------

(defun %zl-prop-name (p) (and (consp p) (zatom-p (first p)) (zatom-name (first p))))

(defun %zl-object-atom-p (a) (and (zatom-p a) (zatom-zil-get a :object)))

(defun %zl-location-prop-p (p)
  (and (member (%zl-prop-name p) '("IN" "LOC") :test #'string=) (= (length p) 2) (%zl-object-atom-p (second p))))

(defun %zl-direction-prop-p (p)
  (and (consp p) (member (first p) (zgame-directions (zlink-game *zlink*)))
       (not (%zl-location-prop-p p))))

(defun %zl-order-objects (game)
  "Number the objects as ZILF does: in reverse order of first mention (a definition, or an IN, LOC or GLOBAL naming it)."
  (let ((defs (reverse (zgame-objects game))) (seen nil) (mention nil))
    (dolist (o defs) (setf (zatom-zil-get (zobjdef-name o) :object) o))
    (flet ((note (a) (let ((o (and (zatom-p a) (zatom-zil-get a :object))))
                       (when (and o (not (member o seen))) (push o seen) (push o mention)))))
      (dolist (o defs)
        (note (zobjdef-name o))
        (dolist (p (zobjdef-props o))
          (cond ((and (member (%zl-prop-name p) '("IN" "LOC") :test #'string=) (= (length p) 2)) (note (second p)))
                ((equal (%zl-prop-name p) "GLOBAL") (mapc #'note (rest p)))))))
    ;; MENTION is newest first, so it is already the reverse order
    (let ((v (coerce (cons nil mention) 'simple-vector)))
      (loop for i from 1 below (length v) do (setf (zatom-zil-get (zobjdef-name (svref v i)) :number) i))
      v)))

(defun %zl-register (atom list-accessor)
  (let ((l (funcall list-accessor *zlink*)))
    (unless (member atom l) (if (eq list-accessor #'zlink-flags)
                                (setf (zlink-flags *zlink*) (append l (list atom)))
                                (setf (zlink-props *zlink*) (append l (list atom)))))))

(defun %zl-flag-target (atom)
  (or (cdr (assoc atom (zgame-bit-synonyms (zlink-game *zlink*)))) atom))

(defun %zl-number-flags-and-props (game)
  (dolist (pd (reverse (zgame-propdefs game))) (%zl-register (first pd) #'zlink-props))
  (dolist (d (zgame-directions game)) (%zl-register d #'zlink-props))
  (dolist (o (reverse (zgame-objects game)))
    (dolist (p (zobjdef-props o))
      (let ((n (%zl-prop-name p)))
        (cond ((null n))
              ((string= n "FLAGS") (dolist (f (rest p)) (when (zatom-p f) (%zl-register (%zl-flag-target f) #'zlink-flags))))
              ((member n '("DESC" "FLAGS") :test #'string=))
              ((%zl-location-prop-p p))
              (t (%zl-register (first p) #'zlink-props))))))
  (dolist (s (reverse (zgame-syntaxes game)))
    (dolist (f (list (zsyntax-find1 s) (zsyntax-find2 s))) (when (zatom-p f) (%zl-register (%zl-flag-target f) #'zlink-flags))))
  (dolist (f (reverse *zil-noted-flags*))
    (let ((f (%zl-flag-target f)))
      (unless (or (member f (zlink-flags *zlink*)) (zatom-zil-get f :object) (%zil-constant-defined-p f))
        (%zl-register f #'zlink-flags))))
  (dolist (p (reverse *zil-noted-properties*)) (%zl-register p #'zlink-props))
  (when (> (length (zlink-flags *zlink*)) (%zl-max-flags))
    (%zl-error "too many flags: ~D (at most ~D in version ~D)" (length (zlink-flags *zlink*)) (%zl-max-flags) (zlink-version *zlink*)))
  (when (> (length (zlink-props *zlink*)) (%zl-max-props))
    (%zl-error "too many properties: ~D (at most ~D in version ~D)" (length (zlink-props *zlink*)) (%zl-max-props) (zlink-version *zlink*))))

(defun %zil-constant-defined-p (a) (member a (zgame-constants (zlink-game *zlink*))))

(defun %zl-flag-number (a) (let ((i (position (%zl-flag-target a) (zlink-flags *zlink*)))) (and i (- (%zl-max-flags) 1 i))))
(defun %zl-prop-number (a) (let ((i (position a (zlink-props *zlink*)))) (and i (- (%zl-max-props) i))))

;;; ---- vocabulary ------------------------------------------------------------------------------------------------------

(defun %zl-object-words (game)
  "Register the words in the objects' SYNONYM, ADJECTIVE, PLURAL and PSEUDO properties."
  (dolist (o (zgame-objects game))
    (dolist (p (zobjdef-props o))
      (let ((n (%zl-prop-name p)))
        (cond ((member n '("SYNONYM" "PLURAL") :test #'string=)
               (dolist (w (rest p)) (when (zatom-p w) (zil-add-vocab (zatom-name w) +ps-object+))))
              ((equal n "ADJECTIVE") (dolist (w (rest p)) (when (zatom-p w) (zil-add-vocab (zatom-name w) +ps-adj+))))
              ((equal n "PSEUDO") (dolist (w (rest p)) (when (stringp w) (zil-add-vocab w +ps-object+)))))))))

(defun %zl-apply-synonyms (game)
  (dolist (s (reverse (zgame-synonyms game)))
    (destructuring-bind (kind original &rest synonyms) s
      (declare (ignore kind))
      (let ((src (zil-vocab-word (%zil-name-string original))))
        (dolist (syn synonyms)
          (%zil-merge-word (zil-vocab-word (%zil-name-string syn)) src))))))

(defun %zl-number-actions (game)
  (let ((actions nil))
    (dolist (s (reverse (zgame-syntaxes game)))
      (let* ((routine (zsyntax-action s))
             (cname (if (zsyntax-action-name s)
                        (let ((n (zatom-name (zsyntax-action-name s)))) (if (and (> (length n) 1) (string= "V?" n :end2 2)) n (concatenate 'string "V?" n)))
                        (let ((n (zatom-name routine))) (if (and (> (length n) 2) (string= "V-" n :end2 2))
                                                            (concatenate 'string "V?" (subseq n 2)) (concatenate 'string "V?" n)))))
             (entry (assoc cname actions :test #'string=)))
        (unless entry (setq entry (list cname routine nil)) (setq actions (append actions (list entry))))
        (when (zsyntax-preaction s) (setf (third entry) (zsyntax-preaction s)))
        (setf (getf (zatom-zil (zil-atom cname)) :action) (position entry actions))))
    (setf (zlink-actions *zlink*) actions)))

;;; ---- constants ------------------------------------------------------------------------------------------------------------

(defun %zl-string-handle (text)
  (let* ((l *zlink*) (s (zil-translate-string text)))
    (or (gethash s (zlink-strings l))
        (prog1 (setf (gethash s (zlink-strings l)) (+ #x4000 (zlink-string-count l)))
          (push s (zlink-string-list l)) (incf (zlink-string-count l))))))

(defparameter *zl-part-constants*
  '(("PS?OBJECT" . 128) ("PS?VERB" . 64) ("PS?ADJECTIVE" . 32) ("PS?DIRECTION" . 16) ("PS?PREPOSITION" . 8)
    ("PS?BUZZ-WORD" . 4) ("P1?OBJECT" . 0) ("P1?VERB" . 1) ("P1?ADJECTIVE" . 2) ("P1?DIRECTION" . 3) ("P1?NONE" . 0)))

(defun %zl-word (text) (gethash (string-downcase text) (zgame-vocab (zlink-game *zlink*))))

(defun %zl-prefixed (name prefix) (and (> (length name) (length prefix)) (string= prefix name :end2 (length prefix)) (subseq name (length prefix))))

(defparameter *zl-exit-constants*
  '(("REXIT" 0 0) ("UEXIT" 1 2) ("NEXIT" 2 3) ("FEXIT" 3 4) ("CEXIT" 4 5) ("DEXIT" 5 6)
    ("NEXITSTR" 0 0) ("FEXITFCN" 0 0) ("CEXITFLAG" 1 4) ("CEXITSTR" 1 1) ("DEXITOBJ" 1 1) ("DEXITSTR" 1 2))
  "The sizes of direction exits and the offsets of their fields (version 3, version 4 and later), which ZILCH and ZILF
define for games that don't: Infocom's own parsers read exits with them.")

(defun %zl-atom-value (a)
  (let ((n (zatom-name a)) (key (zatom-key a)) (l *zlink*))
    (cond ((string= n "T") 1)
          ((zatom-zil-get a :number))
          ((zatom-zil-get a :routine-index) (+ #x2000 (zatom-zil-get a :routine-index)))
          ((%zl-flag-number a))
          ((string= n "LAST-OBJECT") (1- (length (zlink-objects l))))
          ((string= n "%MAX-PROPERTY") (%zl-max-props))
          ((string= n "LOW-DIRECTION") (let ((ns (remove nil (mapcar #'%zl-prop-number (zgame-directions (zlink-game l))))))
                                         (if ns (reduce #'min ns) (%zl-max-props))))
          ((string= n "VERBS") (zlink-vtbl l)) ((string= n "ACTIONS") (zlink-atbl l))
          ((string= n "PREACTIONS") (zlink-patbl l)) ((string= n "PREPOSITIONS") (zlink-prtbl l))
          ((string= n "VOCAB") (zlink-dict l))
          ((assoc n *zl-part-constants* :test #'string=) (cdr (assoc n *zl-part-constants* :test #'string=)))
          ((%zil-constant-defined-p a) (%zl-value (zatom-gval a)))
          ((%zl-prefixed key "P?") (or (%zl-prop-number (zil-atom (%zl-prefixed key "P?")))
                                       (%zl-error "no property ~A" (%zl-prefixed key "P?"))))
          ((%zl-prefixed key "V?") (or (getf (zatom-zil a) :action) (%zl-error "no action ~A" n)))
          ((%zl-prefixed key "W?") (%zl-word-address (zil-word-constant-text (%zl-prefixed key "W?"))))
          ((%zl-prefixed key "ACT?") (let ((w (%zl-word (%zl-prefixed key "ACT?"))))
                                       (if (and w (%zword-has w +ps-verb+)) (zword-verb w) (%zl-error "no verb ~A" n))))
          ((%zl-prefixed key "PR?") (let ((w (%zl-word (%zl-prefixed key "PR?"))))
                                      (if (and w (%zword-has w +ps-prep+)) (zword-prep w) (%zl-error "no preposition ~A" n))))
          ((%zl-prefixed key "A?") (let ((w (%zl-word (%zl-prefixed key "A?"))))
                                     (if (and w (%zword-has w +ps-adj+)) (zword-adj w) (%zl-error "no adjective ~A" n))))
          ((zatom-zil-get a :global-index) (+ 16 (zatom-zil-get a :global-index)))
          ((and (zil-gassigned-p a) (not (zil-type-is (zatom-gval a) +za-zil-global+))) (%zl-value (zatom-gval a)))
          ((string= n "SERIAL") 0)       ; ZILCH's count of compilations, which Infocom's $VERIFY 1066 prints
          ((assoc n *zl-exit-constants* :test #'string=)
           (let ((e (cdr (assoc n *zl-exit-constants* :test #'string=)))) (if (< (zlink-version l) 4) (first e) (second e))))
          (t (%zl-error "~A has no value: it is not an object, routine, constant, flag or property" n)))))

(defun %zl-word-address (text)
  (or (gethash (string-downcase text) (zlink-word-addr *zlink*))
      (%zl-error "the word ~S is not in the dictionary" text)))

(defun %zl-value (x)
  "The 16-bit value of the constant X, once memory is laid out."
  (cond ((integerp x) (%zs x))
        ((characterp x) (char-code x))
        ((stringp x) (%zl-string-handle x))
        ((zatom-p x) (%zl-atom-value x))
        ((zil-false-p x) 0)
        ((ztable-p x) (or (ztable-address x) (%zl-error "a table was not laid out")))
        ((zil-type-is x +za-voc+) (%zl-word-address (zobj-value x)))
        ((or (zil-type-is x +za-byte+) (zil-type-is x +za-word+)) (%zl-value (zobj-value x)))
        ((zil-form-p x)
         (let ((items (zobj-value x)))
           (cond ((null items) 0)
                 ((and (zatom-p (first items)) (member (zatom-name (first items)) '("GVAL" "QUOTE") :test #'string=))
                  (%zl-value (second items)))
                 (t (%zl-value (let ((*zenv* nil)) (zil-eval x)))))))
        ((zil-type-is x +za-zil-global+) (%zl-value (first (zobj-value x))))
        ((zil-type-is x +za-constant+) (%zl-value (second (zobj-value x))))
        ((zil-type-is x +za-routine+) (%zl-value (first (zobj-value x))))
        ((zil-type-is x +za-object+) (%zl-value (first (zobj-value x))))
        (t (%zl-error "~A can't be a value in the game" (zil-unparse x)))))

;;; ---- memory --------------------------------------------------------------------------------------------------------------
;;; Memory is built in two passes over the same description: the first computes sizes and addresses, the second writes.
;;; A "chunk" is a list of items: (:BYTE value), (:WORD value), (:BYTES list-of-bytes).

(defvar *zl-mem* nil)
(defvar *zl-pos* 0)
(defvar *zl-writing* nil)

(defun %zl-emit-byte (v) (when *zl-writing* (setf (aref *zl-mem* *zl-pos*) (logand (if (integerp v) v (%zl-value v)) #xFF))) (incf *zl-pos*))
(defun %zl-emit-word (v)
  (when *zl-writing*
    (let ((u (%zu (if (integerp v) v (%zl-value v))))) (setf (aref *zl-mem* *zl-pos*) (ash u -8) (aref *zl-mem* (1+ *zl-pos*)) (logand u #xFF))))
  (incf *zl-pos* 2))
(defun %zl-emit-bytes (bytes) (dolist (b bytes) (%zl-emit-byte b)))

(defun %zl-emit-table (tb &aux (*zl-where* (format nil "the table ~:[of ~D elements~*~;~*~A~]" (ztable-name tb)
                                                       (length (ztable-elements tb)) (and (ztable-name tb) (zatom-name (ztable-name tb))))))
  (setf (ztable-address tb) *zl-pos*)
  (loop for v across (ztable-elements tb) for k across (ztable-kinds tb)
        do (case k
             (:byte (%zl-emit-byte (if *zl-writing* (%zl-value v) 0)))
             (:skip)
             (t (%zl-emit-word (if *zl-writing* (%zl-value v) 0))))))

;;; Property values: a list of (:BYTE x) / (:WORD x) for one property.
(defun %zl-direction-items (p)
  "The bytes of a direction property (DIR TO room), (DIR SORRY \"text\"), (DIR PER routine), (DIR TO room IF global
[ELSE \"text\"]), (DIR TO room IF door IS OPEN [ELSE \"text\"]), (DIR room) or (DIR \"text\")."
  (let ((to nil) (sorry nil) (per nil) (if-x nil) (open nil) (else nil) (items (rest p)) (first t) (v3 (< (zlink-version *zlink*) 4)))
    (loop while items
          do (let* ((a (pop items)) (n (and (zatom-p a) (zatom-name a))))
               (cond ((equal n "TO") (setq to (pop items)))
                     ((equal n "SORRY") (setq sorry (pop items)))
                     ((equal n "PER") (setq per (pop items)))
                     ((equal n "IF") (setq if-x (pop items)))
                     ((equal n "IS") (pop items) (setq open t))
                     ((equal n "ELSE") (setq else (pop items)))
                     ((and (stringp a) (equal n nil) (null items) else) nil)
                     ((stringp a) (if first (setq sorry a) (setq else a)))
                     (first (setq to a))
                     (t (%zl-error "the exit ~A has something unexpected: ~A" (zil-unparse p) (zil-unparse a))))
               (setq first nil)))
    (let ((obj (if v3 :byte :word)))
      (cond (per (if v3 (list (list :word per) (list :byte 0)) (list (list :word per) (list :word 0))))
            ((null to) (if v3 (list (list :word sorry)) (list (list :word sorry) (list :byte 0))))
            ((null if-x) (list (list obj to)))
            (open (if v3 (list (list :byte to) (list :byte if-x) (list :word (or else 0)) (list :byte 0))
                      (list (list :word to) (list :word if-x) (list :word (or else 0)))))
            (t (if v3 (list (list :byte to) (list :byte if-x) (list :word (or else 0)))
                   (list (list :word to) (list :word (or else 0)) (list :byte if-x))))))))

(defun %zl-property-items (p)
  (let ((n (%zl-prop-name p)) (vals (rest p)) (v3 (< (zlink-version *zlink*) 4)))
    (flet ((word-of (w) (cond ((zatom-p w) (%zobj +za-voc+ (string-downcase (zatom-name w))))
                              ((stringp w) (%zobj +za-voc+ (string-downcase w)))
                              (t 0))))
      (cond ((member n '("SYNONYM" "PLURAL") :test #'string=) (mapcar (lambda (w) (list :word (word-of w))) vals))
            ((equal n "ADJECTIVE")
             (if v3 (mapcar (lambda (w) (list :byte (if (zatom-p w) (zil-atom (concatenate 'string "A?" (string-upcase (zatom-name w)))) 0))) vals)
                 (mapcar (lambda (w) (list :word (word-of w))) vals)))
            ((and (equal n "GLOBAL") v3) (mapcar (lambda (o) (list :byte o)) vals))
            ((equal n "PSEUDO") (mapcar (lambda (x) (list :word (if (stringp x) (word-of x) x))) vals))
            ((%zl-direction-prop-p p) (%zl-direction-items p))
            ((null vals) (%zl-error "the property ~A has no value" n))
            (t (mapcar (lambda (v) (if (zil-type-is v +za-byte+) (list :byte (zobj-value v)) (list :word v))) vals))))))

(defun %zl-items-size (items) (reduce #'+ items :key (lambda (i) (if (eq (first i) :byte) 1 2))))

(defun %zl-emit-property-table (o)
  (let* ((*zl-where* (format nil "the object ~A" (zatom-name (zobjdef-name o))))
         (desc (find "DESC" (zobjdef-props o) :key #'%zl-prop-name :test #'equal))
         (text (if (and desc (stringp (second desc))) (zm-encode-text (zil-translate-string (second desc)) (zlink-version *zlink*)) nil))
         (v3 (< (zlink-version *zlink*) 4))
         (props (remove-if (lambda (p) (or (null (%zl-prop-name p)) (member (%zl-prop-name p) '("DESC" "FLAGS") :test #'string=)
                                           (%zl-location-prop-p p)))
                           (zobjdef-props o))))
    (setf (zatom-zil-get (zobjdef-name o) :ptable) *zl-pos*)
    (%zl-emit-byte (floor (length text) 2)) (%zl-emit-bytes text)
    (dolist (p (sort (copy-list props) #'> :key (lambda (p) (or (%zl-prop-number (first p)) 0))))
      (let* ((num (%zl-prop-number (first p))) (items (%zl-property-items p)) (len (%zl-items-size items)))
        (when (> len (if v3 8 64)) (%zl-error "the property ~A of ~A is too long (~D bytes)" (%zl-prop-name p) (zatom-name (zobjdef-name o)) len))
        (if v3
            (%zl-emit-byte (+ (* 32 (1- len)) num))
            (if (<= len 2) (%zl-emit-byte (logior num (if (= len 2) #x40 0)))
                (progn (%zl-emit-byte (logior #x80 num)) (%zl-emit-byte (logior #x80 (if (= len 64) 0 len))))))
        (dolist (i items) (if (eq (first i) :byte) (%zl-emit-byte (if *zl-writing* (second i) 0)) (%zl-emit-word (if *zl-writing* (second i) 0))))))
    (%zl-emit-byte 0)))

(defun %zl-emit-object-table ()
  (let* ((l *zlink*) (objs (zlink-objects l)) (v3 (< (zlink-version l) 4)) (game (zlink-game l)))
    (setf (getf (zlink-addresses l) :objects) *zl-pos*)
    ;; property defaults
    (loop for num from 1 to (%zl-max-props)
          do (let* ((atom (nth (- (%zl-max-props) num) (zlink-props l)))
                    (pd (and atom (assoc atom (zgame-propdefs game)))))
               (%zl-emit-word (if (and pd *zl-writing*) (%zl-value (second pd)) 0))))
    (setf (getf (zlink-addresses l) :entries) *zl-pos*)
    ;; entries: attributes, parent, sibling, child, property table
    (loop for i from 1 below (length objs)
          do (let* ((o (svref objs i)) (attrs (make-array (if v3 4 6) :initial-element 0)))
               (dolist (p (zobjdef-props o))
                 (when (equal (%zl-prop-name p) "FLAGS")
                   (dolist (f (rest p))
                     (let ((k (%zl-flag-number f)))
                       (when k (setf (aref attrs (floor k 8)) (logior (aref attrs (floor k 8)) (ash #x80 (- (mod k 8))))))))))
               (map nil #'%zl-emit-byte attrs)
               (dolist (rel '(:parent :sibling :child))
                 (let ((x (or (zatom-zil-get (zobjdef-name o) rel) 0)))
                   (if v3 (%zl-emit-byte x) (%zl-emit-word x))))
               (%zl-emit-word (or (zatom-zil-get (zobjdef-name o) :ptable) 0))))))

(defun %zl-build-tree ()
  "Set each object's parent, sibling and child as ZILF does: children inserted at the front in definition order, except that a
parent's first-defined child goes just after its last-defined one."
  (let* ((objs (zlink-objects *zlink*)) (defs (reverse (zgame-objects (zlink-game *zlink*)))) (parent (make-hash-table :test 'eq)))
    (dolist (o defs)
      (dolist (p (zobjdef-props o))
        (when (%zl-location-prop-p p) (setf (gethash o parent) (zatom-zil-get (second p) :object)))))
    (let ((order (copy-list defs)))
      (dolist (par defs)
        (let ((kids (remove-if-not (lambda (o) (eq (gethash o parent) par)) defs)))
          (when (cdr kids)
            (let ((first (first kids)) (last (car (last kids))))
              (setq order (remove first order))
              (let ((pos (position last order))) (setq order (append (subseq order 0 (1+ pos)) (list first) (subseq order (1+ pos)))))))))
      (loop for i from 1 below (length objs) do (let ((a (zobjdef-name (svref objs i)))) (setf (zatom-zil-get a :parent) 0 (zatom-zil-get a :sibling) 0 (zatom-zil-get a :child) 0)))
      (dolist (o order)
        (let ((par (gethash o parent)))
          (when par
            (let ((a (zobjdef-name o)) (pa (zobjdef-name par)))
              (setf (zatom-zil-get a :parent) (zatom-zil-get pa :number)
                    (zatom-zil-get a :sibling) (zatom-zil-get pa :child)
                    (zatom-zil-get pa :child) (zatom-zil-get a :number)))))))))

;;; ---- the dictionary and the syntax tables ------------------------------------------------------------------------------

(defun %zl-word-values (w)
  "The two value bytes of the word W's dictionary entry.  The parser reads the value of the part of speech the entry's
low flag bits name (verb 1, adjective 2, direction 3) from the first byte and any other part's from the second; with
those bits 0 the first byte holds the preposition's (or buzz word's) value.  When a word has more parts with values than
fit, a direction wins over a verb and a verb over an adjective, as the parser needs."
  (let* ((v3 (< (zlink-version *zlink*) 4)) (first (zword-first-bits w)))
    (flet ((has (p) (and (%zword-has w p) (or (/= p +ps-adj+) v3)))
           (dir-value () (or (%zl-prop-number (zil-atom (string-upcase (or (zword-dir w) (zword-text w))))) 0)))
      (let ((v1 (cond ((= first +ps-verb-first+) (zword-verb w))
                      ((= first +ps-adj-first+) (zword-adj w))
                      ((= first +ps-dir-first+) (dir-value))
                      ((has +ps-prep+) (zword-prep w))
                      ((has +ps-buzz+) (zword-buzz w))
                      (t 0)))
            (v2 (cond ((and (/= first 0) (has +ps-prep+)) (zword-prep w))
                      ((and (/= first +ps-dir-first+) (has +ps-dir+)) (dir-value))
                      ((and (/= first +ps-verb-first+) (has +ps-verb+)) (zword-verb w))
                      ((and (/= first +ps-adj-first+) (has +ps-adj+)) (zword-adj w))
                      (t 0))))
        (values v1 v2)))))

(defun %zl-key< (a b)
  (loop for x in a for y in b do (cond ((< x y) (return t)) ((> x y) (return nil))) finally (return nil)))

(defun %zl-emit-dictionary ()
  (let* ((l *zlink*) (v (zlink-version l)) (game (zlink-game l))
         (keyed (mapcar (lambda (w) (cons (zm-dictionary-key (zword-text w) v) w)) (reverse (zgame-vocab-order game))))
         (unique nil))
    ;; words that encode to the same key share one entry (the first defined)
    (dolist (k keyed) (let ((old (assoc (car k) unique :test #'equal)))
                        (if old (%zil-merge-word (cdr old) (cdr k)) (push k unique))))
    (setq unique (sort unique #'%zl-key< :key #'car))
    (setf (zlink-dict l) *zl-pos*)
    (let ((seps '(#\, #\. #\")))
      (%zl-emit-byte (length seps)) (dolist (c seps) (%zl-emit-byte (char-code c)))
      (%zl-emit-byte (+ (if (< v 4) 4 6) 3))
      (%zl-emit-word (length unique))
      (dolist (k unique)
        (let ((addr *zl-pos*) (w (cdr k)))
          (setf (gethash (zword-text w) (zlink-word-addr l)) addr)
          (%zl-emit-bytes (car k))
          (multiple-value-bind (v1 v2) (%zl-word-values w)
            (%zl-emit-byte (logior (zword-pos w) (zword-first-bits w))) (%zl-emit-byte v1) (%zl-emit-byte v2))))
      ;; every word sharing an entry's key points at it
      (dolist (k keyed)
        (let ((entry (assoc (car k) unique :test #'equal)))
          (setf (gethash (zword-text (cdr k)) (zlink-word-addr l)) (gethash (zword-text (cdr entry)) (zlink-word-addr l)))))
      (values seps unique))))

(defun %zl-emit-syntax-tables ()
  (let* ((l *zlink*) (game (zlink-game l)) (syntaxes (reverse (zgame-syntaxes game))) (verbs nil) (tables nil))
    (dolist (s syntaxes) (pushnew (zsyntax-verb s) verbs))
    (setq verbs (nreverse verbs))
    (dolist (verb verbs)
      (let ((lines (reverse (remove-if-not (lambda (s) (eq (zsyntax-verb s) verb)) syntaxes))))
        (push (cons verb *zl-pos*) tables)
        (%zl-emit-byte (length lines))
        (dolist (s lines)
          (flet ((prep (a) (if a (zword-prep (%zl-word (zatom-name a))) 0))
                 (find-of (a) (if a (or (%zl-flag-number a) (%zl-value a)) 0)))
            (%zl-emit-byte (+ (zsyntax-nobj s) (zsyntax-special s)))
            (%zl-emit-byte (prep (zsyntax-prep1 s))) (%zl-emit-byte (prep (zsyntax-prep2 s)))
            (%zl-emit-byte (if *zl-writing* (find-of (zsyntax-find1 s)) 0)) (%zl-emit-byte (if *zl-writing* (find-of (zsyntax-find2 s)) 0))
            (%zl-emit-byte (zsyntax-opts1 s)) (%zl-emit-byte (zsyntax-opts2 s))
            (%zl-emit-byte (let ((cname (first (find (zsyntax-action s) (zlink-actions l) :key #'second))))
                             (or (getf (zatom-zil (zil-atom (or (and (zsyntax-action-name s)
                                                                     (let ((n (zatom-name (zsyntax-action-name s))))
                                                                       (if (%zl-prefixed n "V?") n (concatenate 'string "V?" n))))
                                                                cname)))
                                       :action)
                                 0)))))))
    (setf (zlink-vtbl l) *zl-pos*)
    (loop for k from 255 downto 1
          do (let ((verb (find-if (lambda (v) (let ((w (%zl-word (zatom-name v)))) (and w (= (zword-verb w) k)))) verbs)))
               (%zl-emit-word (if verb (cdr (assoc verb tables)) 0))))
    (setf (zlink-atbl l) *zl-pos*)
    (dolist (a (zlink-actions l)) (%zl-emit-word (if (and *zl-writing* (zatom-zil-get (second a) :routine-index)) (%zl-value (second a)) 0)))
    (setf (zlink-patbl l) *zl-pos*)
    (dolist (a (zlink-actions l)) (%zl-emit-word (if (and *zl-writing* (third a) (zatom-zil-get (third a) :routine-index)) (%zl-value (third a)) 0)))
    (setf (zlink-prtbl l) *zl-pos*)
    (let ((preps (remove-if-not (lambda (w) (%zword-has w +ps-prep+)) (reverse (zgame-vocab-order game)))))
      (%zl-emit-word (length preps))
      (dolist (w preps)
        (%zl-emit-word (if *zl-writing* (%zl-word-address (zword-text w)) 0)) (%zl-emit-word (zword-prep w))))))

(defun %zl-emit-header ()
  (let ((l *zlink*)) (declare (ignore l)) (dotimes (i 64) (%zl-emit-byte 0))))

(defun %zl-layout ()
  "Lay out (or, when *ZL-WRITING*, write) the whole memory.  Returns its size and the start of static memory."
  (let ((*zl-pos* 0) (l *zlink*) (static 0))
    (%zl-emit-header)
    (%zl-emit-object-table)
    (loop for i from 1 below (length (zlink-objects l)) do (%zl-emit-property-table (svref (zlink-objects l) i)))
    (dolist (tb (reverse (zgame-tables (zlink-game l)))) (unless (ztable-pure-p tb) (%zl-emit-table tb)))
    (setq static *zl-pos*)
    (dolist (tb (reverse (zgame-tables (zlink-game l)))) (when (ztable-pure-p tb) (%zl-emit-table tb)))
    (%zl-emit-dictionary)
    (%zl-emit-syntax-tables)
    (values *zl-pos* static)))

(defun %zl-write-header (mem static)
  (let* ((l *zlink*) (v (zlink-version l)) (game (zlink-game l)))
    (flet ((w (a x) (setf (aref mem a) (ash (%zu x) -8) (aref mem (1+ a)) (logand (%zu x) #xFF))))
      (setf (aref mem 0) v)
      (setf (aref mem 1) (if (and (< v 4) (zgame-time-status game)) 2 0))
      (let ((rel (zil-find-atom "RELEASEID"))) (w 2 (if (and rel (integerp (zatom-gval rel))) (zatom-gval rel) 1)))
      (w 4 (length mem)) (w 6 0) (w 8 (zlink-dict l)) (w 10 (getf (zlink-addresses l) :objects)) (w 12 0) (w 14 static)
      (loop for c across (multiple-value-bind (s mi h d mo y) (get-decoded-time) (declare (ignore s mi h)) (format nil "~2,'0D~2,'0D~2,'0D" (mod y 100) mo d))
            for a from 18 do (setf (aref mem a) (char-code c)))
      (setf (aref mem #x1E) 6 (aref mem #x1F) (char-code #\A) (aref mem #x20) 24 (aref mem #x21) 80)
      (when (>= v 5) (w #x22 80) (w #x24 24) (setf (aref mem #x26) 1 (aref mem #x27) 1))
      (setf (aref mem #x32) 1))))

;;; ---- linking routines ------------------------------------------------------------------------------------------------------

(defun %zl-resolve-code (form)
  "FORM with each (%ZREF x) replaced by the value of X."
  (cond ((atom form) form)
        ((eq (car form) '%zref) (%zl-value (second form)))
        ((eq (car form) 'quote) form)
        (t (let ((out nil) (f form))
             (loop while (consp f) do (push (%zl-resolve-code (car f)) out) (setq f (cdr f)))
             (let ((r (nreverse out))) (when f (setf (cdr (last r)) f)) r)))))


(defvar *zil-compile-routines* t "When true, routines are compiled; otherwise they run in the evaluator.")

(defun zil-build (game &key (name "game"))
  "Build the ZMACHINE for the ZGAME (whose definitions have been read)."
  (let* ((*zil-game* game) (*zlink* (%make-zlink game)) (l *zlink*)
         (*zil-noted-flags* nil) (*zil-noted-properties* nil))
    (setf (zlink-version l) (zgame-version game))
    (%zl-run-hooks)
    (%zl-apply-propspecs game)
    (let* ((globals (%zl-number-globals game))
           (routines (%zl-number-routines game)))
      (setf (zlink-objects l) (%zl-order-objects game))
      (%zl-object-words game)
      (let* ((entry (zil-find-atom (zgame-entry game)))
             (code (map 'simple-vector (lambda (r) (zil-translate-routine r)) routines)))
        (unless (and entry (zatom-zil-get entry :routine-index)) (%zl-error "the game has no routine ~A to start with" (zgame-entry game)))
        (%zl-number-flags-and-props game)
        (%zl-apply-synonyms game)
        (%zl-number-actions game)
        (%zl-build-tree)
        ;; pass 1: addresses; pass 2: contents
        (multiple-value-bind (size static) (%zl-layout)
          (let ((*zl-mem* (make-array size :element-type '(unsigned-byte 8) :initial-element 0)) (*zl-writing* t))
            (%zl-layout)
            (%zl-write-header *zl-mem* static)
            (let* ((fns (map 'simple-vector (lambda (c r) (let ((*zl-where* (format nil "the routine ~A" (zatom-name (zroutine-name r)))))
                                                          (%zl-resolve-code c)))
                             code routines))
                   (gvals (map 'simple-vector (lambda (g) (let ((*zl-where* (format nil "the global ~A" (zatom-name (zglobal-name g)))))
                                                          (%zl-value (zglobal-value g))))
                              globals))
                   (m (%make-zmachine :version (zlink-version l) :initial-mem *zl-mem* :initial-globals gvals
                                      :global-names (map 'simple-vector (lambda (g) (zatom-name (zglobal-name g))) globals)
                                      :objects-addr (getf (zlink-addresses l) :objects)
                                      :obj-entry-addr (getf (zlink-addresses l) :entries)
                                      :obj-size (if (< (zlink-version l) 4) 9 14)
                                      :object-count (1- (length (zlink-objects l)))
                                      :routine-names (map 'simple-vector (lambda (r) (zatom-name (zroutine-name r))) routines)
                                      :dict-addr (zlink-dict l) :dict-separators '(#\, #\. #\")
                                      :entry (+ #x2000 (zatom-zil-get entry :routine-index))
                                      :game game :name name)))
              (setf (zmachine-strings m) (coerce (reverse (zlink-string-list l)) 'simple-vector))
              (%zl-index-dictionary m)
              (setf (zmachine-routines m)
                    (map 'simple-vector (lambda (f) (if *zil-compile-routines* (compile nil f) (coerce f 'function))) fns))
              m)))))))

(defun %zl-index-dictionary (m)
  "Make the table READ uses to find a word's entry from its encoded key."
  (let* ((mem (zmachine-initial-mem m)) (d (zmachine-dict-addr m)) (nsep (aref mem d)) (len (aref mem (+ d nsep 1)))
         (count (logior (ash (aref mem (+ d nsep 2)) 8) (aref mem (+ d nsep 3)))) (start (+ d nsep 4))
         (keylen (if (< (zmachine-version m) 4) 4 6)) (h (zmachine-dict-entries m)))
    (dotimes (i count)
      (let ((a (+ start (* i len)))) (setf (gethash (coerce (subseq mem a (+ a keylen)) 'list) h) a)))))
