;;;; 00-zil-objects.lisp -- the ZIL Tool Kit: MDL objects, atoms and oblists, types, errors, the printer.
;;;;
;;;; ZIL is two languages.  Outside a ROUTINE it is MDL, the Lisp of MIT's Dynamic Modelling group, used at compile time to
;;;; define objects, tables, vocabulary and macros.  Inside a ROUTINE it is a small language for the Z-machine.  This file is
;;;; the MDL side's data.  The MDL types map onto Lisp ones where they can:
;;;;
;;;;   FIX -> integer          STRING -> string          LIST -> list (NIL is the empty LIST, which is TRUE in MDL)
;;;;   CHARACTER -> character  VECTOR -> vector           ATOM -> ZATOM
;;;;
;;;; and every other type (FORM, FALSE, SEGMENT, FUNCTION, MACRO, ADECL, a NEWTYPE, ...) is a ZOBJ: a type atom and the value
;;;; of its primitive type.  FALSE is a ZOBJ, so the empty LIST and FALSE are different, as in MDL.
;;;;
;;;; Atoms live in one table: an atom written with a trailer (FOO!-BAR) is a different atom from FOO, named "FOO" but
;;;; interned under "FOO!-BAR".  Packages (PACKAGE, ENTRY, USE) are accepted but do not separate names; see the manual.

(in-package :cl)

;;; ---- errors ---------------------------------------------------------------------------------------------------------

(define-condition zil-error (error)
  ((text :initarg :text :initform "" :reader zil-error-text)
   (where :initarg :where :initform nil :accessor zil-error-where))
  (:report (lambda (c s)
             (let ((w (zil-error-where c)))
               (format s "~A~@[ (~A~@[ line ~D~])~]" (zil-error-text c) (car w) (cadr w))))))

(defvar *zil-where* nil "The file and line being read or evaluated, (FILE LINE), for error messages.")

(defun %zil-error (fmt &rest args)
  "Signal a ZIL-ERROR with the message made by FORMAT from FMT and ARGS."
  (error 'zil-error :text (apply #'format nil fmt args) :where *zil-where*))

;;; ---- atoms and oblists --------------------------------------------------------------------------------------------------

(defvar +zunbound+ (make-symbol "UNBOUND") "The value of an atom with no value.")

(defstruct (zatom (:constructor %make-zatom (name key)) (:print-function %print-zatom))
  name                          ; the print name
  key                           ; the name it is interned under ("FOO" or "FOO!-BAR")
  (gval +zunbound+)             ; the global value
  (lval +zunbound+)             ; the top-level local value (bindings are in *ZENV*)
  (props nil)                   ; PUTPROP associations, an alist keyed by atom
  (oblist nil)                  ; the oblist this atom names (MOBLIST)
  (type nil)                    ; a ZTYPE when the atom names a type
  (zil nil))                    ; the game definitions made with this atom (a plist; see 30-zil-model.lisp)

(defun %print-zatom (a s d) (declare (ignore d)) (format s "#<ZIL atom ~A>" (zatom-key a)))

(defvar *zil-atoms* (make-hash-table :test 'equal) "Every atom, by the name it is interned under.")

(defun zil-atom (name)
  "The atom interned under NAME (a string such as \"FOO\" or \"FOO!-BAR\"), made if it does not exist."
  (or (gethash name *zil-atoms*)
      (setf (gethash name *zil-atoms*)
            (let ((p (search "!-" name)))
              (%make-zatom (if (and p (> p 0)) (subseq name 0 p) name) name)))))

(defun zil-find-atom (name) "The atom interned under NAME, or NIL." (gethash name *zil-atoms*))

(defstruct (zoblist (:constructor %make-zoblist (name)))
  name                          ; the atom naming it
  (atoms (make-hash-table :test 'equal)))

(defun %zil-oblist-of (atom)
  "The oblist named by ATOM, made the first time."
  (or (zatom-oblist atom) (setf (zatom-oblist atom) (%make-zoblist atom))))

(defun %zil-oblist-lookup (pname ol)
  "The atom called PNAME in the oblist OL, or NIL."
  (gethash pname (zoblist-atoms ol)))

(defun %zil-oblist-insert (pname ol)
  "Put an atom called PNAME in the oblist OL (it is interned as PNAME!-oblist-name) and return it."
  (or (%zil-oblist-lookup pname ol)
      (let ((a (zil-atom (format nil "~A!-~A" pname (zatom-key (zoblist-name ol))))))
        (setf (zatom-name a) pname
              (gethash pname (zoblist-atoms ol)) a))))

;;; ---- types ---------------------------------------------------------------------------------------------------------

(defstruct (ztype (:constructor %make-ztype (atom primtype)))
  atom                          ; the type's name
  primtype                      ; the atom of its primitive type (LIST, VECTOR, STRING, FIX, ATOM, ...)
  (decl nil)                    ; the DECL given to NEWTYPE
  (applier nil)                 ; APPLYTYPE: how an object of this type is applied
  (evaluator nil)               ; EVALTYPE
  (printer nil))                ; PRINTTYPE

(defstruct (zobj (:constructor %zobj (type value)) (:print-function %print-zobj))
  type                          ; the type's atom
  value)                        ; the value as an object of the primitive type

(defun %print-zobj (o s d) (declare (ignore d)) (format s "#<ZIL ~A>" (zatom-name (zobj-type o))))

(defmacro %defzatoms (&rest specs)
  "Define variables holding the atoms named in SPECS: each is (VARIABLE \"NAME\")."
  `(progn ,@(mapcar (lambda (s) `(defvar ,(first s) (zil-atom ,(second s)))) specs)))

(%defzatoms (+za-fix+ "FIX") (+za-float+ "FLOAT") (+za-list+ "LIST") (+za-vector+ "VECTOR") (+za-uvector+ "UVECTOR")
            (+za-string+ "STRING") (+za-atom+ "ATOM") (+za-character+ "CHARACTER") (+za-form+ "FORM")
            (+za-false+ "FALSE") (+za-segment+ "SEGMENT") (+za-function+ "FUNCTION") (+za-macro+ "MACRO")
            (+za-subr+ "SUBR") (+za-fsubr+ "FSUBR") (+za-oblist+ "OBLIST") (+za-adecl+ "ADECL") (+za-decl+ "DECL")
            (+za-word+ "WORD") (+za-byte+ "BYTE") (+za-table+ "TABLE") (+za-splice+ "SPLICE") (+za-lval+ "LVAL")
            (+za-gval+ "GVAL") (+za-quote+ "QUOTE") (+za-t+ "T") (+za-else+ "ELSE") (+za-env+ "ENVIRONMENT")
            (+za-activation+ "ACTIVATION") (+za-voc+ "VOC") (+za-routine+ "ROUTINE") (+za-object+ "OBJECT")
            (+za-any+ "ANY") (+za-offset+ "OFFSET") (+za-semi+ "SEMI") (+za-unquote+ "UNQUOTE")
            (+za-quasiquote+ "QUASIQUOTE") (+za-bits+ "BITS") (+za-tuple+ "TUPLE") (+za-local+ "LOCAL")
            (+za-zil-global+ "GLOBAL") (+za-constant+ "CONSTANT") (+za-oblist-var+ "OBLIST"))

(defvar *zil-types* nil "The type atoms, in the order they were made (for ALLTYPES).")

(defun %zil-deftype (atom primtype)
  "Make ATOM name a type whose primitive type is the atom PRIMTYPE."
  (unless (zatom-type atom) (push atom *zil-types*))
  (setf (zatom-type atom) (%make-ztype atom primtype)))

(dolist (spec '(("FIX" "FIX") ("FLOAT" "FLOAT") ("LIST" "LIST") ("VECTOR" "VECTOR") ("UVECTOR" "UVECTOR")
                ("STRING" "STRING") ("ATOM" "ATOM") ("CHARACTER" "FIX") ("FORM" "LIST") ("FALSE" "LIST")
                ("SEGMENT" "LIST") ("FUNCTION" "LIST") ("MACRO" "LIST") ("SUBR" "SUBR") ("FSUBR" "SUBR")
                ("OBLIST" "OBLIST") ("ADECL" "VECTOR") ("DECL" "LIST") ("WORD" "FIX") ("BYTE" "FIX")
                ("TABLE" "TABLE") ("SPLICE" "LIST") ("ENVIRONMENT" "FRAME") ("ACTIVATION" "FRAME") ("VOC" "ATOM")
                ("ROUTINE" "LIST") ("OBJECT" "LIST") ("OFFSET" "VECTOR") ("SEMI" "STRING") ("BITS" "WORD")
                ("TUPLE" "VECTOR") ("LVAL" "ATOM") ("GVAL" "ATOM") ("UNBOUND" "ATOM") ("FRAME" "FRAME")
                ("TYPE-C" "ATOM") ("STRUCTURED" "LIST") ("PRIMTYPE-C" "ATOM") ("BOOLEAN" "LIST") ("CONSTANT" "LIST")
                ("GLOBAL" "LIST") ("INTERNAL" "VECTOR") ("ZIL-TABLE" "TABLE") ("SPLICE-ATOM" "ATOM")))
  (%zil-deftype (zil-atom (first spec)) (zil-atom (second spec))))

(defvar +zfalse+ (%zobj +za-false+ nil) "The FALSE value written <>.")

(defmacro zil-false-p (x) `(let ((%x ,x)) (and (zobj-p %x) (eq (zobj-type %x) +za-false+))))
(defmacro zil-true-p (x) `(not (zil-false-p ,x)))
(defun zil-bool (x) "T (the atom) when X is true, otherwise FALSE." (if x +za-t+ +zfalse+))

(defun %zform (&rest items) "A FORM of ITEMS." (%zobj +za-form+ items))
(defun zil-form-p (x) (and (zobj-p x) (eq (zobj-type x) +za-form+)))
(defun zil-segment-p (x) (and (zobj-p x) (eq (zobj-type x) +za-segment+)))
(defun zil-adecl-p (x) (and (zobj-p x) (eq (zobj-type x) +za-adecl+)))
(defun zil-splice-p (x) (and (zobj-p x) (eq (zobj-type x) +za-splice+)))
(defun zil-type-is (x atom) (and (zobj-p x) (eq (zobj-type x) atom)))

(defun %zil-vector-p (x) (and (vectorp x) (not (stringp x))))

(defun zil-type-of (x)
  "The type atom of the MDL object X."
  (cond ((zobj-p x) (let ((v (zobj-value x)))
                       ;; .X and ,X read as <LVAL X> and <GVAL X>, whose types are LVAL and GVAL as in ZILF
                       (if (and (eq (zobj-type x) +za-form+) (consp v) (member (first v) (list +za-lval+ +za-gval+))
                                (consp (cdr v)) (zatom-p (second v)) (null (cddr v)))
                           (first v)
                           (zobj-type x))))
        ((integerp x) +za-fix+)
        ((stringp x) +za-string+)
        ((listp x) +za-list+)
        ((zatom-p x) +za-atom+)
        ((characterp x) +za-character+)
        ((%zil-vector-p x) +za-vector+)
        ((floatp x) +za-float+)
        ((zoblist-p x) +za-oblist+)
        ((zsubr-p x) (if (zsubr-fsubr-p x) +za-fsubr+ +za-subr+))
        ((ztable-p x) +za-table+)
        ((zenv-p x) +za-env+)
        (t +za-any+)))

(defun zil-primtype-of (x)
  "The atom of X's primitive type."
  (let ((ti (zatom-type (zil-type-of x))))
    (if ti (ztype-primtype ti) +za-any+)))

;;; ---- applicable objects that are not MDL structures -------------------------------------------------------------------

(defstruct (zsubr (:constructor %make-zsubr (name fn fsubr-p)) (:print-function %print-zsubr))
  name fn fsubr-p)
(defun %print-zsubr (o s d) (declare (ignore d)) (format s "#<ZIL ~:[SUBR~;FSUBR~] ~A>" (zsubr-fsubr-p o) (zsubr-name o)))

(defstruct (zenv (:constructor %make-zenv (bindings)))
  bindings)                     ; the binding list current when the environment was taken

;;; A table made at compile time by TABLE, ITABLE, LTABLE, ... : it becomes bytes in the game's memory.
(defstruct (ztable (:constructor %make-ztable) (:print-function %print-ztable))
  (elements (vector))           ; the elements, as a vector of MDL values
  (kinds nil)                   ; for each element, :WORD or :BYTE (NIL when all are WORD)
  (byte-p nil)                  ; (BYTE): every element is a byte
  (pure-p nil)                  ; in read-only memory
  (length-p nil)                ; (LENGTH): the first element is the count
  (lexv-p nil)                  ; (LEXV): records of a word and two bytes
  (string-p nil)                ; (STRING): strings are stored as their bytes
  (address nil)                 ; its address once the image is laid out
  (name nil))                   ; an atom naming it, if any (for listings)

(defun %print-ztable (o s d) (declare (ignore d)) (format s "#<ZIL TABLE ~D>" (length (ztable-elements o))))

;;; ---- the printer ----------------------------------------------------------------------------------------------------

(defun %zil-atom-text (a)
  "How the atom A is written: its name, with a backslash before characters that would end it, and its trailer."
  (let ((n (zatom-key a)))
    (with-output-to-string (s)
      (loop for c across n for i from 0
            do (when (or (member c '(#\Space #\Tab #\Newline #\< #\> #\( #\) #\[ #\] #\{ #\} #\" #\; #\' #\, #\% #\# #\: #\` #\~))
                         (and (eql i 0) (member c '(#\. #\!))))
                 (write-char #\\ s))
               (write-char c s)))))

(defun %zil-write-string (str s)
  (write-char #\" s)
  (loop for c across str do (when (member c '(#\" #\\)) (write-char #\\ s)) (write-char c s))
  (write-char #\" s))

(defun %zil-print-seq (items open close s readably)
  (write-string open s)
  (let ((first t))
    (map nil (lambda (x) (unless first (write-char #\Space s)) (setq first nil) (zil-print x s readably)) items))
  (write-string close s))

(defun zil-print (x &optional (s *standard-output*) (readably t))
  "Write the MDL object X on S in MDL syntax.  READABLY NIL writes strings and characters as their text (PRINC)."
  (cond ((integerp x) (format s "~D" x))
        ((stringp x) (if readably (%zil-write-string x s) (write-string x s)))
        ((characterp x) (if readably (format s "!\\~C" x) (write-char x s)))
        ((zatom-p x) (if readably (write-string (%zil-atom-text x) s) (write-string (zatom-name x) s)))
        ((listp x) (%zil-print-seq x "(" ")" s readably))
        ((%zil-vector-p x) (%zil-print-seq x "[" "]" s readably))
        ((floatp x) (format s "~F" x))
        ((zobj-p x) (%zil-print-zobj x s readably))
        ((zsubr-p x) (format s "#~:[SUBR~;FSUBR~] ~A" (zsubr-fsubr-p x) (zsubr-name x)))
        ((zoblist-p x) (format s "#OBLIST ~A" (zatom-name (zoblist-name x))))
        ((ztable-p x) (write-string "#TABLE " s) (%zil-print-seq (ztable-elements x) "[" "]" s readably))
        ((zenv-p x) (write-string "#ENVIRONMENT" s))
        (t (format s "~A" x)))
  x)

(defun %zil-print-zobj (x s readably)
  (let ((ty (zobj-type x)) (v (zobj-value x)))
    (cond ((eq ty +za-form+)
           (cond ((and (= (length v) 2) (zatom-p (second v)) (eq (first v) +za-lval+))
                  (write-char #\. s) (zil-print (second v) s readably))
                 ((and (= (length v) 2) (eq (first v) +za-gval+)) (write-char #\, s) (zil-print (second v) s readably))
                 ((and (= (length v) 2) (eq (first v) +za-quote+)) (write-char #\' s) (zil-print (second v) s readably))
                 (t (%zil-print-seq v "<" ">" s readably))))
          ((eq ty +za-segment+) (write-char #\! s) (zil-print (%zobj +za-form+ v) s readably))
          ((and (eq ty +za-false+) (null v)) (write-string "<>" s))
          ((eq ty +za-adecl+) (zil-print (aref v 0) s readably) (write-char #\: s) (zil-print (aref v 1) s readably))
          ((eq ty +za-character+) (zil-print (code-char v) s readably))
          (t (format s "#~A " (%zil-atom-text ty)) (zil-print v s readably)))))

(defun zil-unparse (x &optional (readably t))
  "The text of the MDL object X, as ZIL-PRINT writes it."
  (with-output-to-string (s) (zil-print x s readably)))
