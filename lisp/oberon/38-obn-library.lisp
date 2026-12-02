;;;; 38-obn-library.lisp -- the Oberon Tool Kit: the standard modules Texts, Files, Oberon, Math and Fonts.
;;;;
;;;; Wirth's "Programming in Oberon" does all input and output through the module Texts, with the module Oberon supplying
;;;; the system's global text Log (standard output) and Par (the parameters of the command that is running, the standard
;;;; input), and Files for sequences of bytes.  These modules are DEFINITIONs in PIO's notation, compiled when the system
;;;; is built, and their procedures are Lisp functions named Module.Procedure in the package OBERON-USER (a DEFINITION
;;;; declares a module implemented in Lisp: clients are checked against it and call those functions).  A record field
;;;; written name- in a DEFINITION is part of the representation but hidden from clients.
;;;;
;;;; Representation (the index is the element of the record vector; element 0 is the type descriptor):
;;;;   Texts.Text   1 len, 2 chars (an adjustable vector of character codes)     Texts.Buffer: such a vector
;;;;   Texts.Reader 1 eot 2 fnt 3 col 4 voff 5 text 6 pos      Texts.Scanner: Reader, then 7 nextCh 8 line 9 class 10 i
;;;;                11 x 12 c 13 len 14 s      Texts.Writer 1 buf 2 fnt 3 col 4 voff
;;;;   Files.Rider  1 eof 2 res 3 file 4 pos      Files.File: an OFILE      Oberon.ParList 1 vwr 2 frame 3 text 4 pos
;;;; A text's end of line is 0DX, as in Oberon; Lisp strings (and the files of the host) use newline, converted on the way
;;;; in and out.  A VAR parameter of scalar type reaches these functions as a reference, (getter . setter).

(in-package :cl)

(defun %oberon-defproc (name fn)
  (setf (symbol-function (intern name "OBERON-USER")) fn)
  name)

(defmacro def-oberon-proc (name lambda-list &body body)
  "Define the Lisp implementation of the procedure NAME (\"Module.Procedure\") of a DEFINITION."
  `(%oberon-defproc ,name (lambda ,lambda-list ,@body)))

(defun %olib-var (name) (intern name "OBERON-USER"))

(defun %olib-new (module type-name)
  "A fresh zeroed record of the type TYPE-NAME (or the record a pointer type TYPE-NAME points to) exported by MODULE."
  (let* ((m (oberon-find-module module)) (e (gethash type-name (omodule-exports m))) (ty (cadr e)))
    (%omake (%ot-desc (if (eq (ot-kind ty) :pointer) (%ot-pointee ty) ty)))))

(defun %obuffer () (make-array 64 :adjustable t :fill-pointer 0))

(defun %olib-string (v) (%ovec->string v))

;;; ---- texts <-> Lisp strings -----------------------------------------------------------------------------------------

(defun %otext-chars (text)
  (or (svref text 2) (setf (svref text 2) (%obuffer))))

(defun %otext-sync (text) (setf (svref text 1) (length (%otext-chars text))))

(defun oberon-make-text (&optional (string ""))
  "A new Texts.Text holding STRING (newlines become 0DX)."
  (let* ((text (%olib-new "Texts" "Text")) (chars (%otext-chars text)) (prev 0))
    (dotimes (i (length string))
      (let ((c (char-code (char string i))))
        (cond ((= c 10) (unless (= prev 13) (vector-push-extend 13 chars)))
              (t (vector-push-extend c chars)))
        (setq prev c)))
    (%otext-sync text)
    text))

(defun oberon-text-string (text)
  "The contents of the Texts.Text TEXT as a Lisp string (0DX becomes a newline)."
  (let* ((chars (%otext-chars text)) (out (make-string-output-stream)))
    (dotimes (i (length chars))
      (let ((c (aref chars i))) (write-char (if (= c 13) #\Newline (code-char c)) out)))
    (get-output-stream-string out)))

(defun %oberon-file-path (name)
  (let ((name (%ovec->string name)))
    (if (and (> (length name) 0) (char= (char name 0) #\/)) name (%string-concat (or *oberon-directory* "") name))))

(defun %oread-host-file (name)
  "The contents of the host file NAME (an Oberon file name) as a list of character codes, or :NONE."
  (let ((path (%oberon-file-path name)))
    (if (probe-file path)
        (with-open-file (s path)
          (let ((acc nil))
            (loop (let ((c (read-char s nil :eof))) (when (eq c :eof) (return)) (push (char-code c) acc)))
            (nreverse acc)))
        :none)))

(defun %owrite-host-file (name codes)
  (with-open-file (s (%oberon-file-path name) :direction :output :if-exists :supersede :if-does-not-exist :create)
    (dolist (c codes) (write-char (code-char c) s))))

;;; ---- Texts and Fonts and Oberon -------------------------------------------------------------------------------------

(defparameter *oberon-fonts-definition*
  "DEFINITION Fonts;
     TYPE Font;
     VAR Default: Font;
     PROCEDURE This(name: ARRAY OF CHAR): Font;
   END Fonts.")

(defparameter *oberon-files-definition*
  "DEFINITION Files;
     TYPE File;
       Rider = RECORD eof: BOOLEAN; res: INTEGER; file-: File; pos-: INTEGER END;
     PROCEDURE Old(name: ARRAY OF CHAR): File;
     PROCEDURE New(name: ARRAY OF CHAR): File;
     PROCEDURE Register(f: File);
     PROCEDURE Close(f: File);
     PROCEDURE Purge(f: File);
     PROCEDURE Length(f: File): INTEGER;
     PROCEDURE GetDate(f: File; VAR t, d: INTEGER);
     PROCEDURE Set(VAR r: Rider; f: File; pos: INTEGER);
     PROCEDURE Pos(VAR r: Rider): INTEGER;
     PROCEDURE Base(VAR r: Rider): File;
     PROCEDURE Read(VAR r: Rider; VAR ch: CHAR);
     PROCEDURE ReadByte(VAR r: Rider; VAR x: BYTE);
     PROCEDURE ReadInt(VAR r: Rider; VAR x: INTEGER);
     PROCEDURE ReadReal(VAR r: Rider; VAR x: REAL);
     PROCEDURE ReadString(VAR r: Rider; VAR x: ARRAY OF CHAR);
     PROCEDURE Write(VAR r: Rider; ch: CHAR);
     PROCEDURE WriteByte(VAR r: Rider; x: BYTE);
     PROCEDURE WriteInt(VAR r: Rider; x: INTEGER);
     PROCEDURE WriteReal(VAR r: Rider; x: REAL);
     PROCEDURE WriteString(VAR r: Rider; x: ARRAY OF CHAR);
     PROCEDURE Delete(name: ARRAY OF CHAR; VAR res: INTEGER);
     PROCEDURE Rename(old, new: ARRAY OF CHAR; VAR res: INTEGER);
   END Files.")

(defparameter *oberon-texts-definition*
  "DEFINITION Texts;
     IMPORT Files, Fonts;
     CONST replace = 0; insert = 1; delete = 2;
       Inval = 0; Name = 1; String = 2; Int = 3; Real = 4; Char = 6;
     TYPE Buffer;
       Text = POINTER TO RECORD len: INTEGER; chars-: Buffer END;
       Reader = RECORD eot: BOOLEAN; fnt: Fonts.Font; col, voff: INTEGER; text-: Text; pos-: INTEGER END;
       Scanner = RECORD (Reader)
         nextCh: CHAR; line, class, i: INTEGER; x: REAL; c: CHAR; len: INTEGER; s: ARRAY 32 OF CHAR
       END;
       Writer = RECORD buf: Buffer; fnt: Fonts.Font; col, voff: INTEGER END;
     PROCEDURE Open(t: Text; name: ARRAY OF CHAR);
     PROCEDURE Delete(t: Text; beg, end: INTEGER);
     PROCEDURE Insert(t: Text; pos: INTEGER; b: Buffer);
     PROCEDURE Append(t: Text; b: Buffer);
     PROCEDURE ChangeLooks(t: Text; beg, end: INTEGER; sel: SET; fnt: Fonts.Font; col, voff: INTEGER);
     PROCEDURE OpenReader(VAR r: Reader; t: Text; pos: INTEGER);
     PROCEDURE Read(VAR r: Reader; VAR ch: CHAR);
     PROCEDURE Pos(VAR r: Reader): INTEGER;
     PROCEDURE OpenScanner(VAR S: Scanner; t: Text; pos: INTEGER);
     PROCEDURE Scan(VAR S: Scanner);
     PROCEDURE OpenWriter(VAR w: Writer);
     PROCEDURE SetFont(VAR w: Writer; fnt: Fonts.Font);
     PROCEDURE SetColor(VAR w: Writer; col: INTEGER);
     PROCEDURE SetOffset(VAR w: Writer; voff: INTEGER);
     PROCEDURE Write(VAR w: Writer; ch: CHAR);
     PROCEDURE WriteLn(VAR w: Writer);
     PROCEDURE WriteString(VAR w: Writer; s: ARRAY OF CHAR);
     PROCEDURE WriteInt(VAR w: Writer; x, n: INTEGER);
     PROCEDURE WriteHex(VAR w: Writer; x: INTEGER);
     PROCEDURE WriteReal(VAR w: Writer; x: REAL; n: INTEGER);
     PROCEDURE WriteRealFix(VAR w: Writer; x: REAL; n, k: INTEGER);
     PROCEDURE Load(VAR r: Files.Rider; t: Text);
     PROCEDURE Store(VAR r: Files.Rider; t: Text);
   END Texts.")

(defparameter *oberon-oberon-definition*
  "DEFINITION Oberon;
     IMPORT Texts;
     TYPE Viewer; Frame;
       ParList = POINTER TO RECORD vwr: Viewer; frame: Frame; text: Texts.Text; pos: INTEGER END;
     VAR Log: Texts.Text; Par: ParList; pos: INTEGER;
     PROCEDURE Time(): INTEGER;
     PROCEDURE GetSelection(VAR text: Texts.Text; VAR beg, end, time: INTEGER);
     PROCEDURE This(): Texts.Text;
   END Oberon.")

(defparameter *oberon-math-definition*
  "DEFINITION Math;
     CONST pi = 3.14159265; e = 2.71828183;
     PROCEDURE sqrt(x: REAL): REAL;
     PROCEDURE exp(x: REAL): REAL;
     PROCEDURE ln(x: REAL): REAL;
     PROCEDURE sin(x: REAL): REAL;
     PROCEDURE cos(x: REAL): REAL;
     PROCEDURE arctan(x: REAL): REAL;
     PROCEDURE arcsin(x: REAL): REAL;
     PROCEDURE arccos(x: REAL): REAL;
     PROCEDURE arctan2(y, x: REAL): REAL;
   END Math.")

(defun %oberon-define-library-module (source)
  (multiple-value-bind (forms errors modules) (oberon-translate source)
    (when errors (error "Internal error in a standard Oberon module:~%~A" (%oberon-errors-string errors)))
    (%oberon-commit-modules modules)
    (dolist (f forms) (eval f))))

(%oberon-define-library-module *oberon-fonts-definition*)
(%oberon-define-library-module *oberon-files-definition*)
(%oberon-define-library-module *oberon-texts-definition*)
(%oberon-define-library-module *oberon-oberon-definition*)
(%oberon-define-library-module *oberon-math-definition*)

;;; ---- Fonts --------------------------------------------------------------------------------------------------------------

(defstruct (ofont (:copier nil)) name)
(setf (symbol-value (%olib-var "Fonts.Default")) (make-ofont :name "Syntax10.Scn.Fnt"))
(def-oberon-proc "Fonts.This" (name) (make-ofont :name (%ovec->string name)))

;;; ---- Math ---------------------------------------------------------------------------------------------------------------

(def-oberon-proc "Math.sqrt" (x) (when (< x 0d0) (%oerror "Math.sqrt of the negative number ~A" x)) (%osingle (sqrt x)))
(def-oberon-proc "Math.exp" (x) (%osingle (exp x)))
(def-oberon-proc "Math.ln" (x) (when (<= x 0d0) (%oerror "Math.ln of ~A, which is not positive" x)) (%osingle (log x)))
(def-oberon-proc "Math.sin" (x) (%osingle (sin x)))
(def-oberon-proc "Math.cos" (x) (%osingle (cos x)))
(def-oberon-proc "Math.arctan" (x) (%osingle (atan x)))
(def-oberon-proc "Math.arcsin" (x) (when (> (abs x) 1d0) (%oerror "Math.arcsin of ~A" x)) (%osingle (asin x)))
(def-oberon-proc "Math.arccos" (x) (when (> (abs x) 1d0) (%oerror "Math.arccos of ~A" x)) (%osingle (acos x)))
(def-oberon-proc "Math.arctan2" (y x) (%osingle (atan y x)))

;;; ---- Texts: writing ---------------------------------------------------------------------------------------------------

(defvar *oberon-echo-stream* nil
  "The stream that text appended to Oberon.Log is also written to (NIL: *STANDARD-OUTPUT* at that time).")

(defun %owr-buf (w) (or (svref w 1) (setf (svref w 1) (%obuffer))))
(defun %owr-put (w code) (vector-push-extend code (%owr-buf w)) nil)
(defun %owr-put-string (w str) (dotimes (i (length str)) (%owr-put w (char-code (char str i)))))

(def-oberon-proc "Texts.OpenWriter" (w) (setf (svref w 1) (%obuffer) (svref w 2) (symbol-value (%olib-var "Fonts.Default")) (svref w 3) 0 (svref w 4) 0) nil)
(def-oberon-proc "Texts.SetFont" (w f) (setf (svref w 2) f) nil)
(def-oberon-proc "Texts.SetColor" (w c) (setf (svref w 3) c) nil)
(def-oberon-proc "Texts.SetOffset" (w o) (setf (svref w 4) o) nil)
(def-oberon-proc "Texts.Write" (w ch) (%owr-put w ch))
(def-oberon-proc "Texts.WriteLn" (w) (%owr-put w 13))
(def-oberon-proc "Texts.WriteString" (w s)
  (let ((n (%ostr-length s))) (dotimes (i n) (%owr-put w (%ostr-ref s i)))) nil)

(defun %opad-left (str n)
  (if (< (length str) n) (%string-concat (make-string (- n (length str)) :initial-element #\Space) str) str))

(def-oberon-proc "Texts.WriteInt" (w x n) (%owr-put-string w (%opad-left (format nil "~D" x) n)))

(def-oberon-proc "Texts.WriteHex" (w x)
  (let ((u (logand x 4294967295)) (digits "0123456789ABCDEF"))
    (%owr-put w 32)
    (loop for k from 7 downto 0 do (%owr-put w (char-code (char digits (logand (ash u (* -4 k)) 15)))))))

(defun %oreal-string (x n)
  "X written as Oberon's Texts.WriteReal does, right-aligned in N characters: [-]d.ddddddE+nn with up to 8 digits."
  (if (= x 0d0)
      (%opad-left "0" n)
      (let* ((neg (< x 0d0)) (r (abs (rational x))) (ndig (max 2 (min 8 (- n 6))))
             (e10 (floor (log (float r 1d0) 10))))
        (flet ((pow10 (k) (if (>= k 0) (expt 10 k) (/ 1 (expt 10 (- k))))))
          (loop (unless (>= r (pow10 (+ e10 1))) (return)) (setq e10 (+ e10 1)))
          (loop (unless (< r (pow10 e10)) (return)) (setq e10 (- e10 1)))
          (let ((m (floor (+ (/ r (pow10 (- e10 (- ndig 1)))) 1/2))))
            (when (>= m (expt 10 ndig)) (setq m (floor m 10) e10 (+ e10 1)))
            (let* ((ds (format nil "~D" m))
                   (body (format nil "~A~A.~AE~A~A~A" (if neg "-" " ") (subseq ds 0 1) (subseq ds 1)
                                 (if (< e10 0) "-" "+") (if (< (abs e10) 10) "0" "") (abs e10))))
              (%opad-left body n)))))))

(def-oberon-proc "Texts.WriteReal" (w x n) (%owr-put-string w (%oreal-string x n)))

(defun %ofixed-string (x n k)
  (let* ((neg (< x 0d0)) (r (abs (rational x))) (scaled (floor (+ (* r (expt 10 k)) 1/2)))
         (ip (floor scaled (expt 10 k))) (fp (mod scaled (expt 10 k)))
         (fs (if (> k 0) (let ((s (format nil "~D" fp))) (%string-concat "." (make-string (- k (length s)) :initial-element #\0) s)) "")))
    (%opad-left (format nil "~A~D~A" (if (and neg (> scaled 0)) "-" "") ip fs) n)))

(def-oberon-proc "Texts.WriteRealFix" (w x n k) (%owr-put-string w (%ofixed-string x n (max k 0))))

;;; ---- Texts: texts and readers -----------------------------------------------------------------------------------------

(def-oberon-proc "Texts.Open" (text name)
  (let ((codes (%oread-host-file name)) (chars (%otext-chars text)) (prev 0))
    (setf (fill-pointer chars) 0)
    (unless (eq codes :none)
      (dolist (c codes)
        (cond ((= c 10) (unless (= prev 13) (vector-push-extend 13 chars)))
              (t (vector-push-extend c chars)))
        (setq prev c)))
    (%otext-sync text) nil))

(defun %otext-check (text) (or text (%onil)))

(def-oberon-proc "Texts.Delete" (text beg end)
  (let* ((chars (%otext-chars (%otext-check text))) (n (length chars)) (beg (max 0 beg)) (end (min n end)))
    (when (< beg end)
      (replace chars chars :start1 beg :start2 end)
      (setf (fill-pointer chars) (- n (- end beg)))
      (%otext-sync text))
    nil))

(def-oberon-proc "Texts.Insert" (text pos buf)
  (let* ((chars (%otext-chars (%otext-check text))) (n (length chars)) (pos (max 0 (min pos n))) (b (or buf (%obuffer))) (k (length b))
         (tail (subseq chars pos n)))
    (setf (fill-pointer chars) pos)
    (dotimes (i k) (vector-push-extend (aref b i) chars))
    (dotimes (i (length tail)) (vector-push-extend (aref tail i) chars))
    (setf (fill-pointer b) 0)
    (%otext-sync text) nil))

(defun %oberon-echo (chars)
  (let ((out (or *oberon-echo-stream* *standard-output*)))
    (dotimes (i (length chars))
      (let ((c (aref chars i))) (write-char (if (= c 13) #\Newline (code-char c)) out)))))

(def-oberon-proc "Texts.Append" (text buf)
  (let ((chars (%otext-chars (%otext-check text))) (b (or buf (%obuffer))))
    (when (eq text (symbol-value (%olib-var "Oberon.Log"))) (%oberon-echo b))
    (dotimes (i (length b)) (vector-push-extend (aref b i) chars))
    (setf (fill-pointer b) 0)
    (%otext-sync text) nil))

(def-oberon-proc "Texts.ChangeLooks" (text beg end sel fnt col voff)
  (declare (ignore text beg end sel fnt col voff)) nil)

(def-oberon-proc "Texts.OpenReader" (r text pos)
  (setf (svref r 1) nil (svref r 2) (symbol-value (%olib-var "Fonts.Default")) (svref r 3) 0 (svref r 4) 0
        (svref r 5) (%otext-check text) (svref r 6) (max 0 pos))
  nil)

(defun %orr-read (r)
  "The next character code of reader R (0 past the end, which sets R.eot)."
  (let* ((text (svref r 5)) (pos (svref r 6)) (chars (and text (svref text 2))))
    (if (and chars (< pos (length chars)))
        (progn (setf (svref r 6) (+ pos 1)) (aref chars pos))
        (progn (setf (svref r 1) t) 0))))

(def-oberon-proc "Texts.Read" (r ch) (%oset ch (%orr-read r)))
(def-oberon-proc "Texts.Pos" (r) (svref r 6))

;;; ---- Texts: the scanner ------------------------------------------------------------------------------------------------

(def-oberon-proc "Texts.OpenScanner" (s text pos)
  (funcall (symbol-function (%olib-var "Texts.OpenReader")) s text pos)
  (setf (svref s 7) (%orr-read s) (svref s 8) 0 (svref s 9) 0 (svref s 10) 0 (svref s 11) 0d0 (svref s 12) 0 (svref s 13) 0)
  nil)

(defun %oscan-set-name (s codes)
  (let ((v (svref s 14)) (n (min (length codes) 31)))
    (dotimes (i 32) (setf (svref v i) 0))
    (dotimes (i n) (setf (svref v i) (nth i codes)))
    (setf (svref s 13) n)))

(defun %oscan-alnum-p (c)
  (or (and (>= c 48) (<= c 57)) (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))))
(defun %oscan-hex-p (c) (or (and (>= c 48) (<= c 57)) (and (>= c 65) (<= c 70))))
(defun %oscan-digit-p (c) (and (>= c 48) (<= c 57)))

(defun %oscan-number (s negative)
  "Scan the number whose first digit is the scanner's nextCh (the reader is one past it); NEGATIVE: a minus sign came before."
  (let* ((r s) (text (svref r 5)) (chars (%otext-chars text)) (start (- (svref r 6) 1)) (n (length chars))
         (j start))
    (flet ((at (k) (if (< k n) (aref chars k) 0)))
      (loop (unless (%oscan-hex-p (at j)) (return)) (setq j (+ j 1)))
      (let ((end j) (class 0) (ival 0) (xval 0d0))
        (cond
          ((= (at j) 72)                ; H: hexadecimal
           (setq ival (parse-integer (%ocodes->string chars start j) :radix 16) class 3 end (+ j 1))
           (setq ival (%oint32 ival)))
          (t
           (setq j start)
           (loop (unless (%oscan-digit-p (at j)) (return)) (setq j (+ j 1)))
           (cond
             ((and (= (at j) 46) (%oscan-digit-p (at (+ j 1))))     ; a real: digits . digits [E|D [+-] digits]
              (let ((k (+ j 1)))
                (loop (unless (%oscan-digit-p (at k)) (return)) (setq k (+ k 1)))
                (when (or (= (at k) 69) (= (at k) 68))
                  (let ((m (+ k 1)))
                    (when (or (= (at m) 43) (= (at m) 45)) (setq m (+ m 1)))
                    (when (%oscan-digit-p (at m))
                      (loop (unless (%oscan-digit-p (at m)) (return)) (setq m (+ m 1)))
                      (setq k m))))
                (setq xval (%osingle (%obn-parse-real (%ocodes->string chars start k))) class 4 end k)))
             (t (setq ival (%oint32 (parse-integer (%ocodes->string chars start j))) class 3 end j)))))
        ;; position the reader after the item
        (setf (svref r 6) end)
        (setf (svref r 7) (%orr-read r))
        (setf (svref s 9) class)
        (if (= class 3)
            (setf (svref s 10) (if negative (%oint32 (- ival)) ival))
            (setf (svref s 11) (if negative (- xval) xval)))
        nil))))

(defun %ocodes->string (chars start end)
  (let ((out (make-string-output-stream)))
    (loop for k from start below end do (write-char (code-char (aref chars k)) out))
    (get-output-stream-string out)))

(def-oberon-proc "Texts.Scan" (s)
  (let ((ch (svref s 7)))
    ;; skip blanks, counting lines
    (loop
      (cond ((svref s 1) (return))
            ((= ch 13) (setf (svref s 8) (+ 1 (svref s 8))))
            ((> ch 32) (return)))
      (setq ch (%orr-read s)))
    (cond
      ((svref s 1) (setf (svref s 9) 0 (svref s 7) 0))
      ;; a name: letters, digits, '.', '/' and '_'
      ((or (and (>= ch 65) (<= ch 90)) (and (>= ch 97) (<= ch 122)))
       (let ((acc nil))
         (loop (push ch acc) (setq ch (%orr-read s))
               (unless (or (%oscan-alnum-p ch) (= ch 46) (= ch 47) (= ch 95)) (return)))
         (%oscan-set-name s (nreverse acc))
         (setf (svref s 9) 1 (svref s 7) ch)))
      ;; a string
      ((= ch 34)
       (let ((acc nil))
         (setq ch (%orr-read s))
         (loop (when (or (= ch 34) (svref s 1)) (return)) (push ch acc) (setq ch (%orr-read s)))
         (unless (svref s 1) (setq ch (%orr-read s)))
         (%oscan-set-name s (nreverse acc))
         (setf (svref s 9) 2 (svref s 7) ch)))
      ((%oscan-digit-p ch) (%oscan-number s nil))
      ((= ch 45)
       (let ((next (%orr-read s)))
         (if (%oscan-digit-p next)
             (%oscan-number s t)
             (setf (svref s 9) 6 (svref s 12) 45 (svref s 7) next))))
      (t (setf (svref s 12) ch (svref s 9) 6 (svref s 7) (%orr-read s))))
    nil))

;;; ---- Texts: Load and Store -------------------------------------------------------------------------------------------

(def-oberon-proc "Texts.Load" (rider text)
  (let ((chars (%otext-chars (%otext-check text))) (f (svref rider 3)) (pos (svref rider 4)) (prev 0))
    (setf (fill-pointer chars) 0)
    (when f
      (let ((bytes (ofile-bytes f)))
        (loop for k from pos below (length bytes)
              do (let ((c (aref bytes k)))
                   (cond ((= c 10) (unless (= prev 13) (vector-push-extend 13 chars))) (t (vector-push-extend c chars)))
                   (setq prev c)))
        (setf (svref rider 4) (length bytes))))
    (%otext-sync text) nil))

(def-oberon-proc "Texts.Store" (rider text)
  (let ((chars (%otext-chars (%otext-check text))))
    (dotimes (i (length chars))
      (funcall (symbol-function (%olib-var "Files.Write")) rider (if (= (aref chars i) 13) 10 (aref chars i))))
    nil))

;;; ---- Files -------------------------------------------------------------------------------------------------------------

(defstruct (ofile (:copier nil)) name (bytes (make-array 64 :adjustable t :fill-pointer 0)) registered)

(defvar *oberon-files* (make-hash-table :test 'equal) "The registered files of the Oberon file directory, by name.")
(defvar *oberon-write-files* t "When true, Files.Register and Files.Close write the file to the host's disk.")

(defun %ofile-write-out (f)
  (when (and *oberon-write-files* (ofile-registered f))
    (%owrite-host-file (ofile-name f) (coerce (ofile-bytes f) 'list))))

(def-oberon-proc "Files.Old" (name)
  (let* ((n (%ovec->string name)) (f (gethash n *oberon-files*)))
    (or f
        (let ((codes (%oread-host-file n)))
          (if (eq codes :none) nil
              (let ((file (make-ofile :name n :registered t)))
                (dolist (c codes) (vector-push-extend c (ofile-bytes file)))
                (setf (gethash n *oberon-files*) file)
                file))))))

(def-oberon-proc "Files.New" (name) (make-ofile :name (%ovec->string name)))
(def-oberon-proc "Files.Register" (f)
  (when f (setf (ofile-registered f) t (gethash (ofile-name f) *oberon-files*) f) (%ofile-write-out f)) nil)
(def-oberon-proc "Files.Close" (f) (when f (%ofile-write-out f)) nil)
(def-oberon-proc "Files.Purge" (f) (when f (setf (fill-pointer (ofile-bytes f)) 0)) nil)
(def-oberon-proc "Files.Length" (f) (if f (length (ofile-bytes f)) 0))
(def-oberon-proc "Files.GetDate" (f ref-t ref-d) (declare (ignore f)) (%oset ref-t 0) (%oset ref-d 0))

(def-oberon-proc "Files.Set" (r f pos)
  (let ((len (if f (length (ofile-bytes f)) 0)))
    (setf (svref r 1) nil (svref r 2) 0 (svref r 3) f (svref r 4) (max 0 (min pos len))) nil))
(def-oberon-proc "Files.Pos" (r) (svref r 4))
(def-oberon-proc "Files.Base" (r) (svref r 3))

(defun %orider-byte (r)
  "The next byte of rider R, or NIL at the end of the file (which sets R.eof)."
  (let ((f (svref r 3)) (pos (svref r 4)))
    (if (and f (< pos (length (ofile-bytes f))))
        (progn (setf (svref r 4) (+ pos 1)) (aref (ofile-bytes f) pos))
        (progn (setf (svref r 1) t) nil))))

(defun %orider-put (r b)
  (let ((f (svref r 3)) (pos (svref r 4)))
    (unless f (%oerror "Files.Write on a rider that is not set to a file"))
    (let ((bytes (ofile-bytes f)))
      (if (< pos (length bytes)) (setf (aref bytes pos) b) (vector-push-extend b bytes))
      (setf (svref r 4) (+ pos 1)))
    nil))

(def-oberon-proc "Files.Read" (r ch) (let ((b (%orider-byte r))) (%oset ch (or b 0))))
(def-oberon-proc "Files.ReadByte" (r x) (let ((b (%orider-byte r))) (%oset x (or b 0))))
(def-oberon-proc "Files.ReadInt" (r x)
  (let ((v 0) (ok t))
    (dotimes (k 4) (let ((b (%orider-byte r))) (if b (setq v (logior v (ash b (* 8 k)))) (setq ok nil))))
    (%oset x (if ok (%oint32 v) 0))))
(def-oberon-proc "Files.ReadReal" (r x)
  (let ((v 0) (ok t))
    (dotimes (k 4) (let ((b (%orider-byte r))) (if b (setq v (logior v (ash b (* 8 k)))) (setq ok nil))))
    (%oset x (if ok (%oreal-from-bits v) 0d0))))
(def-oberon-proc "Files.ReadString" (r x)
  (let ((i 0))
    (loop (let ((b (%orider-byte r)))
            (when (or (null b) (= b 0)) (return))
            (when (< i (- (length x) 1)) (setf (svref x i) b) (setq i (+ i 1)))))
    (setf (svref x i) 0) nil))

(def-oberon-proc "Files.Write" (r ch) (%orider-put r ch))
(def-oberon-proc "Files.WriteByte" (r x) (%orider-put r x))
(def-oberon-proc "Files.WriteInt" (r x)
  (let ((u (logand x 4294967295))) (dotimes (k 4) (%orider-put r (logand (ash u (* -8 k)) 255)))))
(def-oberon-proc "Files.WriteReal" (r x)
  (let ((u (%oreal-to-bits x))) (dotimes (k 4) (%orider-put r (logand (ash u (* -8 k)) 255)))))
(def-oberon-proc "Files.WriteString" (r x)
  (let ((n (%ostr-length x))) (dotimes (i n) (%orider-put r (%ostr-ref x i))) (%orider-put r 0)))

(defun %oreal-to-bits (x)
  "The IEEE single-precision bits of the REAL X (denormals become zero)."
  (if (= x 0d0) 0
      (multiple-value-bind (m e s) (integer-decode-float x)
        (let ((m24 (ash m -29)) (biased (+ e 29 23 127)))
          (if (<= biased 0) 0
              (logior (if (< s 0) #x80000000 0) (ash biased 23) (logand m24 #x7FFFFF)))))))

(defun %oreal-from-bits (u)
  (let ((e (logand (ash u -23) 255)) (f (logand u #x7FFFFF)))
    (if (= e 0) 0d0
        (let ((v (* (+ (ash 1 23) f) (expt 2d0 (- e 127 23)))))
          (if (logbitp 31 u) (- v) v)))))

(def-oberon-proc "Files.Delete" (name res)
  (let* ((n (%ovec->string name)) (had (gethash n *oberon-files*)) (path (%oberon-file-path name)))
    (remhash n *oberon-files*)
    (let ((on-disk (probe-file path)))
      (when on-disk (ignore-errors (delete-file path)))
      (%oset res (if (or had on-disk) 0 2)))))

(def-oberon-proc "Files.Rename" (old new res)
  (let* ((o (%ovec->string old)) (n (%ovec->string new)) (f (gethash o *oberon-files*)))
    (cond (f (remhash o *oberon-files*)
             (let ((on-disk (probe-file (%oberon-file-path old)))) (when on-disk (ignore-errors (delete-file (%oberon-file-path old)))))
             (setf (ofile-name f) n (gethash n *oberon-files*) f)
             (%ofile-write-out f) (%oset res 0))
          (t (%oset res 2)))))

;;; ---- Oberon -----------------------------------------------------------------------------------------------------------

(defvar *oberon-selection* nil "The selection: (text beg end), or NIL.")
(defvar *oberon-marked-text* nil "The text of the marked viewer (what * names in a command's parameters), or NIL.")

(setf (symbol-value (%olib-var "Oberon.Log")) (oberon-make-text ""))

(defun oberon-log-string ()
  "The contents of the Oberon log (Oberon.Log) as a Lisp string."
  (oberon-text-string (symbol-value (%olib-var "Oberon.Log"))))

(defun oberon-clear-log ()
  "Empty the Oberon log."
  (let ((log (symbol-value (%olib-var "Oberon.Log")))) (setf (fill-pointer (%otext-chars log)) 0) (%otext-sync log) nil))

(defun oberon-set-selection (text &optional (beg 0) end)
  "Make the Texts.Text (or Lisp string) TEXT, from BEG to END, the current selection (what Oberon.GetSelection returns)."
  (let ((tx (if (stringp text) (oberon-make-text text) text)))
    (setq *oberon-selection* (list tx beg (or end (length (%otext-chars tx)))))
    tx))

(defun oberon-clear-selection () (setq *oberon-selection* nil))

(defun oberon-set-marked-text (text)
  "Make TEXT (a Texts.Text or Lisp string, or NIL) the marked viewer's text: what \"*\" names in command parameters."
  (setq *oberon-marked-text* (if (stringp text) (oberon-make-text text) text)))

(defun %oberon-set-par (line start)
  (let ((par (%olib-new "Oberon" "ParList")))
    (setf (svref par 3) (if (stringp line) (oberon-make-text line) line) (svref par 4) start)
    (setf (symbol-value (%olib-var "Oberon.Par")) par)
    (setf (symbol-value (%olib-var "Oberon.pos")) start)
    par))

(def-oberon-proc "Oberon.Time" () (values (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second)))

(def-oberon-proc "Oberon.GetSelection" (rtext rbeg rend rtime)
  (if *oberon-selection*
      (progn (%oset rtext (car *oberon-selection*)) (%oset rbeg (cadr *oberon-selection*)) (%oset rend (caddr *oberon-selection*))
             (%oset rtime 1))
      (progn (%oset rtext nil) (%oset rbeg 0) (%oset rend 0) (%oset rtime -1))))

(def-oberon-proc "Oberon.This" ()
  ;; the input text designated by the parameters of the command, by PIO's conventions
  (let* ((par (symbol-value (%olib-var "Oberon.Par"))) (s (%omake (%ot-desc (cadr (gethash "Scanner" (omodule-exports (oberon-find-module "Texts"))))))))
    (setf (symbol-value (%olib-var "Oberon.pos")) 0)
    (if (null par) nil
        (progn
          (funcall (symbol-function (%olib-var "Texts.OpenScanner")) s (svref par 3) (svref par 4))
          (funcall (symbol-function (%olib-var "Texts.Scan")) s)
          (cond
            ((= (svref s 9) 6)
             (let ((c (svref s 12)))
               (cond ((= c 42) (when *oberon-marked-text* (setf (symbol-value (%olib-var "Oberon.pos")) 0) *oberon-marked-text*))
                     ((= c 64) (and *oberon-selection* (progn (setf (symbol-value (%olib-var "Oberon.pos")) (cadr *oberon-selection*)) (car *oberon-selection*))))
                     ((= c 94) (when *oberon-selection*
                                 (let ((name (string-trim " " (subseq (oberon-text-string (car *oberon-selection*)) (cadr *oberon-selection*) (caddr *oberon-selection*))))
                                       (tx (%olib-new "Texts" "Text")))
                                   (funcall (symbol-function (%olib-var "Texts.Open")) tx (%ostr->vec name))
                                   tx)))
                     (t nil))))
            ((= (svref s 9) 1)
             (let ((tx (%olib-new "Texts" "Text")))
               (funcall (symbol-function (%olib-var "Texts.Open")) tx (svref s 14))
               tx))
            (t nil))))))
