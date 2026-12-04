;;;; 61-xlsx.lisp -- reading Excel workbooks (.xlsx) into data frames.
;;;;
;;;; An .xlsx file is a ZIP archive of XML parts.  This file has what it takes to read one with no outside help: a ZIP directory
;;;; reader, a complete INFLATE (stored, fixed and dynamic Huffman blocks -- Excel uses the dynamic ones), a small XML scanner, and
;;;; the pieces of SpreadsheetML that matter for data: the workbook's sheet list, the shared string table and the cells of a sheet.
;;;; The public entry points are READ-XLSX and XLSX-SHEET-NAMES.  Everything else is %XL-.
;;;;
;;;; Cell values: numbers become integers or floats, text stays text, booleans become "TRUE"/"FALSE", errors (#N/A ...) and empty
;;;; cells become NIL (a missing value).  Dates and times are numbers in Excel (days since 1900) and are read as the numbers they
;;;; are.  Formulas give their last calculated value.  Strings are UTF-8, like all NeoGenera strings.

(in-package :cl)

;;; ---- bytes and ZIP ---------------------------------------------------------------------------------------------------------

(defun %xl-file-bytes (path)
  "The bytes of the file PATH as a vector of integers."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let* ((n (file-length in)) (v (make-array n :initial-element 0)) (i 0))
      (loop (when (>= i n) (return))
            (let ((b (read-byte in nil nil)))
              (unless b (return))
              (setf (aref v i) b)
              (setq i (+ i 1))))
      (if (= i n) v (subseq v 0 i)))))

(defun %xl-u16 (b i) (+ (aref b i) (* 256 (aref b (+ i 1)))))
(defun %xl-u32 (b i) (+ (%xl-u16 b i) (* 65536 (%xl-u16 b (+ i 2)))))

(defun %xl-bytes->string (b start end)
  "The bytes B[START,END) as a string (NeoGenera strings hold UTF-8 bytes, so this is the identity on the text)."
  (let ((s (make-string (- end start))))
    (do ((i start (+ i 1)) (j 0 (+ j 1))) ((>= i end) s)
      (setf (char s j) (code-char (aref b i))))))

(defun %xl-zip-directory (b)
  "The entries of the ZIP archive in the byte vector B: a list of (name method compressed-size size local-header-offset)."
  (when (and (> (length b) 4) (= (aref b 0) #xD0) (= (aref b 1) #xCF))
    (error "This is an old-style Excel file (.xls); save it as .xlsx first"))
  (let ((eocd nil))
    (do ((i (- (length b) 22) (- i 1))) ((or eocd (< i 0)))
      (when (and (= (aref b i) #x50) (= (aref b (+ i 1)) #x4B) (= (aref b (+ i 2)) 5) (= (aref b (+ i 3)) 6))
        (setq eocd i)))
    (unless eocd (error "This is not an .xlsx file (no ZIP directory found)"))
    (let ((count (%xl-u16 b (+ eocd 10))) (pos (%xl-u32 b (+ eocd 16))) (entries nil))
      (dotimes (k count)
        (unless (= (%xl-u32 b pos) #x02014B50) (error "The ZIP directory of this file is damaged"))
        (let ((nlen (%xl-u16 b (+ pos 28))) (elen (%xl-u16 b (+ pos 30))) (clen (%xl-u16 b (+ pos 32))))
          (setq entries (cons (list (%xl-bytes->string b (+ pos 46) (+ pos 46 nlen))
                                    (%xl-u16 b (+ pos 10)) (%xl-u32 b (+ pos 20)) (%xl-u32 b (+ pos 24)) (%xl-u32 b (+ pos 42)))
                              entries))
          (setq pos (+ pos 46 nlen elen clen))))
      (nreverse entries))))

;;; ---- inflate ---------------------------------------------------------------------------------------------------------------

(defvar %xl-len-base #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defvar %xl-len-extra #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defvar %xl-dist-base #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577))
(defvar %xl-dist-extra #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))
(defvar %xl-clen-order #(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))

(defun %xl-huffman (lengths start n)
  "The canonical Huffman decoding table (counts . symbols) for the N code lengths in LENGTHS from START."
  (let ((counts (make-array 16 :initial-element 0)) (offs (make-array 16 :initial-element 0))
        (symbols (make-array (max n 1) :initial-element 0)))
    (dotimes (s n)
      (let ((l (aref lengths (+ start s)))) (setf (aref counts l) (+ 1 (aref counts l)))))
    (do ((l 1 (+ l 1))) ((>= l 15))
      (setf (aref offs (+ l 1)) (+ (aref offs l) (aref counts l))))
    (dotimes (s n)
      (let ((l (aref lengths (+ start s))))
        (when (/= l 0)
          (setf (aref symbols (aref offs l)) s)
          (setf (aref offs l) (+ 1 (aref offs l))))))
    (cons counts symbols)))

(defun %xl-inflate (bytes start usize)
  "The data of the raw deflate stream in BYTES at START: a byte vector of USIZE bytes."
  (let ((pos start) (len (length bytes)) (bitbuf 0) (bitcnt 0) (out (make-array usize :initial-element 0)) (op 0))
    (labels ((need (n)
               (loop while (< bitcnt n)
                     do (when (>= pos len) (error "The compressed data in this file ends too soon"))
                        (setq bitbuf (logior bitbuf (ash (aref bytes pos) bitcnt)) bitcnt (+ bitcnt 8) pos (+ pos 1))))
             (bits (n)
               (need n)
               (let ((v (logand bitbuf (- (ash 1 n) 1))))
                 (setq bitbuf (ash bitbuf (- n)) bitcnt (- bitcnt n))
                 v))
             (put (byte)
               (when (>= op usize) (error "The compressed data in this file is longer than its directory says"))
               (setf (aref out op) byte)
               (setq op (+ op 1)))
             (decode (h)
               (let ((counts (car h)) (symbols (cdr h)) (code 0) (fst 0) (index 0))
                 (do ((l 1 (+ l 1))) ((> l 15) (error "The compressed data in this file is damaged (bad code)"))
                   (setq code (logior code (bits 1)))
                   (let ((cnt (aref counts l)))
                     (when (< (- code cnt) fst)
                       (return-from decode (aref symbols (+ index (- code fst)))))
                     (setq index (+ index cnt) fst (ash (+ fst cnt) 1) code (ash code 1))))))
             (codes (lencode distcode)
               (loop
                 (let ((sym (decode lencode)))
                   (cond ((< sym 256) (put sym))
                         ((= sym 256) (return))
                         (t (let ((li (- sym 257)))
                              (when (>= li 29) (error "The compressed data in this file is damaged (bad length)"))
                              (let* ((m (+ (svref %xl-len-base li) (bits (svref %xl-len-extra li))))
                                     (di (decode distcode)))
                                (when (>= di 30) (error "The compressed data in this file is damaged (bad distance)"))
                                (let ((d (+ (svref %xl-dist-base di) (bits (svref %xl-dist-extra di)))))
                                  (when (> d op) (error "The compressed data in this file is damaged (distance too far)"))
                                  (dotimes (k m) (put (aref out (- op d))))))))))))
             (fixed-block ()
               (let ((ll (make-array 288 :initial-element 8)) (dl (make-array 30 :initial-element 5)))
                 (dotimes (s 288) (setf (aref ll s) (cond ((< s 144) 8) ((< s 256) 9) ((< s 280) 7) (t 8))))
                 (codes (%xl-huffman ll 0 288) (%xl-huffman dl 0 30))))
             (dynamic-block ()
               (let* ((nlen (+ 257 (bits 5))) (ndist (+ 1 (bits 5))) (ncode (+ 4 (bits 4)))
                      (lengths (make-array 320 :initial-element 0)) (total (+ nlen ndist)) (idx 0))
                 (dotimes (i ncode) (setf (aref lengths (svref %xl-clen-order i)) (bits 3)))
                 (let ((lencode (%xl-huffman lengths 0 19)))
                   (dotimes (i 320) (setf (aref lengths i) 0))
                   (loop while (< idx total)
                         do (let ((sym (decode lencode)))
                              (if (< sym 16)
                                  (progn (setf (aref lengths idx) sym) (setq idx (+ idx 1)))
                                  (let ((prev 0) (rep 0))
                                    (cond ((= sym 16)
                                           (when (= idx 0) (error "The compressed data in this file is damaged (bad repeat)"))
                                           (setq prev (aref lengths (- idx 1)) rep (+ 3 (bits 2))))
                                          ((= sym 17) (setq rep (+ 3 (bits 3))))
                                          (t (setq rep (+ 11 (bits 7)))))
                                    (when (> (+ idx rep) total) (error "The compressed data in this file is damaged (bad repeat)"))
                                    (dotimes (k rep) (setf (aref lengths idx) prev) (setq idx (+ idx 1)))))))
                   (codes (%xl-huffman lengths 0 nlen) (%xl-huffman lengths nlen ndist))))))
      (loop
        (let ((final (bits 1)) (type (bits 2)))
          (cond ((= type 0)
                 (setq bitbuf 0 bitcnt 0)
                 (let ((n (%xl-u16 bytes pos)))
                   (setq pos (+ pos 4))
                   (dotimes (k n) (put (aref bytes (+ pos k))))
                   (setq pos (+ pos n))))
                ((= type 1) (fixed-block))
                ((= type 2) (dynamic-block))
                (t (error "The compressed data in this file is damaged (bad block)")))
          (when (= final 1) (return))))
      (if (= op usize) out (subseq out 0 op)))))

(defun %xl-zip-extract (b entry)
  "The bytes of the ZIP entry ENTRY (an element of %XL-ZIP-DIRECTORY's result) in the archive B."
  (let ((name (nth 0 entry)) (method (nth 1 entry)) (usize (nth 3 entry)) (off (nth 4 entry)))
    (unless (= (%xl-u32 b off) #x04034B50) (error "The ZIP entry ~A is damaged" name))
    (let ((start (+ off 30 (%xl-u16 b (+ off 26)) (%xl-u16 b (+ off 28)))))
      (cond ((= method 0) (subseq b start (+ start usize)))
            ((= method 8) (%xl-inflate b start usize))
            (t (error "The ZIP entry ~A uses compression method ~D, which is not supported" name method))))))

(defun %xl-part-text (b dir name)
  "The text of the archive part NAME (a string, minus any byte order mark), or NIL if there is no such part."
  (let ((entry (find name dir :key #'car :test #'string=)))
    (when entry
      (let* ((bytes (%xl-zip-extract b entry)) (n (length bytes))
             (skip (if (and (>= n 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF)) 3 0)))
        (%xl-bytes->string bytes skip n)))))

;;; ---- XML -------------------------------------------------------------------------------------------------------------------

(defun %xl-space-p (c) (or (char= c #\Space) (char= c #\Tab) (char= c #\Newline) (char= c #\Return)))
(defun %xl-local-name (name) (let ((p (position #\: name))) (if p (subseq name (+ p 1)) name)))
(defun %xl-attr (attrs name) (cdr (assoc name attrs :test #'string=)))

(defun %xl-unescape (s)
  "S with the XML entities (&amp; &lt; &gt; &quot; &apos; &#N; &#xH;) replaced."
  (if (not (position #\& s))
      s
      (let ((out (make-string-output-stream)) (i 0) (n (length s)))
        (loop (when (>= i n) (return))
              (let ((c (char s i)) (semi nil) (rep nil))
                (when (char= c #\&)
                  (setq semi (position #\; s :start i))
                  (when semi
                    (let ((ent (subseq s (+ i 1) semi)))
                      (setq rep (cond ((string= ent "amp") "&") ((string= ent "lt") "<") ((string= ent "gt") ">")
                                      ((string= ent "quot") (string #\")) ((string= ent "apos") "'")
                                      ((and (> (length ent) 1) (char= (char ent 0) #\#))
                                       (let ((code (if (member (char ent 1) '(#\x #\X))
                                                       (parse-integer ent :start 2 :radix 16 :junk-allowed t)
                                                       (parse-integer ent :start 1 :junk-allowed t))))
                                         (and code (utf8-from-codes (list code)))))
                                      (t nil))))))
                (if rep
                    (progn (write-string rep out) (setq i (+ semi 1)))
                    (progn (write-char c out) (setq i (+ i 1))))))
        (get-output-stream-string out))))

(defun %xl-unescape-ooxml (s)
  "S with the _xHHHH_ escapes Excel uses for control characters replaced."
  (if (not (search "_x" s))
      s
      (let ((out (make-string-output-stream)) (i 0) (n (length s)))
        (loop (when (>= i n) (return))
              (let ((code (and (<= (+ i 7) n) (char= (char s i) #\_) (char= (char s (+ i 1)) #\x) (char= (char s (+ i 6)) #\_)
                               (parse-integer s :start (+ i 2) :end (+ i 6) :radix 16 :junk-allowed t))))
                (if code
                    (progn (write-string (utf8-from-codes (list code)) out) (setq i (+ i 7)))
                    (progn (write-char (char s i) out) (setq i (+ i 1))))))
        (get-output-stream-string out))))

(defun %xl-attrs (s i)
  "The attributes in the tag text S from index I: an alist of (name . value)."
  (let ((n (length s)) (acc nil))
    (loop
      (loop while (and (< i n) (%xl-space-p (char s i))) do (setq i (+ i 1)))
      (when (>= i n) (return))
      (let ((eq-pos (position #\= s :start i)))
        (when (null eq-pos) (return))
        (let ((name (string-trim (list #\Space #\Tab #\Newline #\Return) (subseq s i eq-pos))) (j (+ eq-pos 1)))
          (loop while (and (< j n) (%xl-space-p (char s j))) do (setq j (+ j 1)))
          (when (>= j n) (return))
          (let* ((q (char s j)) (e (position q s :start (+ j 1))))
            (when (null e) (return))
            (setq acc (cons (cons name (%xl-unescape (subseq s (+ j 1) e))) acc))
            (setq i (+ e 1))))))
    (nreverse acc)))

(defun %xl-find-char (ch text start)
  "The index of the first CH in TEXT at or after START, or NIL.  (POSITION would first turn the whole string into a list, which
makes a scan of a megabyte of XML quadratic; this looks at one character at a time.)"
  (let ((n (length text)) (i start))
    (loop (cond ((>= i n) (return nil))
                ((char= (char text i) ch) (return i))
                (t (setq i (+ i 1)))))))

(defun %xl-scan (text handler)
  "Scan the XML TEXT, calling HANDLER with (:start name attributes), (:end name nil) and (:text string nil) for each start tag, end tag
and run of text, in document order.  Element names have any namespace prefix removed.  A HANDLER that returns :STOP ends the scan."
  (let ((i 0) (n (length text)))
    (loop
      (when (>= i n) (return))
      (let ((lt (%xl-find-char #\< text i)))
        (when (or (null lt) (>= (+ lt 2) n)) (return))
        (when (> lt i)
          (when (eq (funcall handler :text (%xl-unescape (subseq text i lt)) nil) :stop) (return)))
        (cond ((and (char= (char text (+ lt 1)) #\!) (char= (char text (+ lt 2)) #\-))
               (let ((e (search "-->" text :start2 lt))) (setq i (if e (+ e 3) n))))
              ((and (< (+ lt 8) n) (char= (char text (+ lt 2)) #\[))
               (let* ((e (search "]]>" text :start2 lt)) (end (or e n)))
                 (when (eq (funcall handler :text (subseq text (+ lt 9) end) nil) :stop) (return))
                 (setq i (if e (+ e 3) n))))
              ((or (char= (char text (+ lt 1)) #\?) (char= (char text (+ lt 1)) #\!))
               (let ((e (%xl-find-char #\> text lt))) (setq i (if e (+ e 1) n))))
              (t
               (let ((gt (%xl-find-char #\> text lt)))
                 (when (null gt) (return))
                 (let* ((closing (char= (char text (+ lt 1)) #\/))
                        (self (char= (char text (- gt 1)) #\/))
                        (inner (subseq text (+ lt (if closing 2 1)) (if self (- gt 1) gt)))
                        (sp (position-if #'%xl-space-p inner))
                        (name (%xl-local-name (if sp (subseq inner 0 sp) inner)))
                        (attrs (and sp (not closing) (%xl-attrs inner sp))))
                   (setq i (+ gt 1))
                   (cond (closing (when (eq (funcall handler :end name nil) :stop) (return)))
                         (t (when (eq (funcall handler :start name attrs) :stop) (return))
                            (when self (when (eq (funcall handler :end name nil) :stop) (return)))))))))))))

;;; ---- workbook, shared strings, cells ---------------------------------------------------------------------------------------

(defun %xl-ends-with (suffix s)
  (and (>= (length s) (length suffix)) (string= suffix (subseq s (- (length s) (length suffix))))))

(defun %xl-sheet-list (b dir)
  "The sheets of the workbook in the archive B: a list of (name . part-name) in workbook order."
  (let ((wb (%xl-part-text b dir "xl/workbook.xml")) (rels (%xl-part-text b dir "xl/_rels/workbook.xml.rels"))
        (sheets nil) (targets nil))
    (unless (and wb rels) (error "This is not an .xlsx workbook (no xl/workbook.xml)"))
    (%xl-scan wb (lambda (ev x attrs)
                   (when (and (eq ev :start) (string= x "sheet"))
                     (setq sheets (cons (list (%xl-attr attrs "name")
                                              (cdr (find-if (lambda (a) (string= (%xl-local-name (car a)) "id")) attrs)))
                                        sheets)))
                   nil))
    (%xl-scan rels (lambda (ev x attrs)
                     (when (and (eq ev :start) (string= x "Relationship"))
                       (setq targets (cons (cons (%xl-attr attrs "Id") (%xl-attr attrs "Target")) targets)))
                     nil))
    (when (null sheets) (error "This workbook has no sheets"))
    (mapcar (lambda (s)
              (let ((tg (cdr (assoc (second s) targets :test #'equal))))
                (unless tg (error "The workbook has no part for the sheet ~A" (first s)))
                (cons (first s) (if (char= (char tg 0) #\/) (subseq tg 1) (concatenate 'string "xl/" tg)))))
            (reverse sheets))))

(defun %xl-shared-strings (text)
  "The shared string table in the XML TEXT, as a vector."
  (let ((acc nil) (cur nil) (in-t nil) (rph 0))
    (%xl-scan text
              (lambda (ev x attrs)
                (cond ((eq ev :start)
                       (cond ((string= x "si") (setq cur ""))
                             ((string= x "rPh") (setq rph (+ rph 1)))
                             ((and (string= x "t") (= rph 0)) (setq in-t t))))
                      ((eq ev :end)
                       (cond ((string= x "t") (setq in-t nil))
                             ((string= x "rPh") (setq rph (- rph 1)))
                             ((string= x "si") (setq acc (cons (%xl-unescape-ooxml (or cur "")) acc)))))
                      ((and in-t cur) (setq cur (concatenate 'string cur x))))
                nil))
    (coerce (nreverse acc) 'vector)))

(defun %xl-ref (ref)
  "The column number (A = 1) and the row number of the cell reference REF such as \"B12\"."
  (let ((col 0) (i 0) (n (length ref)))
    (loop while (and (< i n) (alpha-char-p (char ref i)))
          do (setq col (+ (* col 26) (- (char-code (char-upcase (char ref i))) 64)) i (+ i 1)))
    (values col (if (< i n) (parse-integer ref :start i) 0))))

(defun %xl-number (s)
  "The number written in S (an integer when it has no point or exponent, else a float); S itself if it is not a number."
  (aref (%convert-column (list s)) 0))

(defun %xl-cell-value (ctype v is sst)
  "The value of a cell of type CTYPE (the t attribute) with value text V and inline string IS; NIL when it is empty."
  (cond ((equal ctype "s")
         (let* ((k (and v (parse-integer v :junk-allowed t))) (s (and k (>= k 0) (< k (length sst)) (aref sst k))))
           (and s (> (length s) 0) s)))
        ((equal ctype "inlineStr") (and is (> (length is) 0) (%xl-unescape-ooxml is)))
        ((or (equal ctype "str") (equal ctype "d")) (and v (> (length v) 0) (%xl-unescape-ooxml v)))
        ((equal ctype "b") (and v (if (string= (string-trim " " v) "1") "TRUE" "FALSE")))
        ((equal ctype "e") nil)
        (t (let ((s (and v (string-trim " " v)))) (and s (> (length s) 0) (%xl-number s))))))

(defun %xl-sheet-rows (text sst row0 row1 col0 col1)
  "The cells of the sheet XML TEXT in rows ROW0 to ROW1 (NIL: no limit) and columns COL0 to COL1 (NIL: no limit): a list, one element
per row that has any value, of (row-number (column . value) ...) in sheet order."
  (let ((rows nil) (cells nil) (rown 0) (coln 0) (ctype nil) (vbuf nil) (ibuf nil) (in-v nil) (in-t nil) (in-is nil) (rph 0))
    (%xl-scan text
              (lambda (ev x attrs)
                (cond ((eq ev :start)
                       (cond ((string= x "row")
                              (let ((r (%xl-attr attrs "r")))
                                (setq rown (if r (parse-integer r) (+ rown 1)) coln 0 cells nil)
                                (if (and row1 (> rown row1)) :stop nil)))
                             ((string= x "c")
                              (let ((r (%xl-attr attrs "r")))
                                (setq coln (if r (values (%xl-ref r)) (+ coln 1)) ctype (%xl-attr attrs "t") vbuf nil ibuf nil)
                                nil))
                             ((string= x "v") (setq in-v t) nil)
                             ((string= x "is") (setq in-is t) nil)
                             ((string= x "rPh") (setq rph (+ rph 1)) nil)
                             ((and (string= x "t") in-is (= rph 0)) (setq in-t t) nil)
                             (t nil)))
                      ((eq ev :end)
                       (cond ((string= x "v") (setq in-v nil))
                             ((string= x "t") (setq in-t nil))
                             ((string= x "is") (setq in-is nil))
                             ((string= x "rPh") (setq rph (- rph 1)))
                             ((string= x "c")
                              (when (and (>= rown row0) (or (null row1) (<= rown row1)) (>= coln col0) (or (null col1) (<= coln col1)))
                                (let ((val (%xl-cell-value ctype vbuf ibuf sst)))
                                  (when val (setq cells (cons (cons coln val) cells))))))
                             ((string= x "row")
                              (when cells (setq rows (cons (cons rown (reverse cells)) rows)) (setq cells nil))))
                       nil)
                      (t (cond (in-v (setq vbuf (if vbuf (concatenate 'string vbuf x) x)))
                               (in-t (setq ibuf (if ibuf (concatenate 'string ibuf x) x))))
                         nil))))
    (nreverse rows)))

;;; ---- data frames -----------------------------------------------------------------------------------------------------------

(defun %xl-column (vals)
  "A column vector from the cell values VALS: a column of numbers with any float in it is made all floats (as READ-CSV does)."
  (let ((present (remove nil vals)))
    (if (and present (every #'realp present) (some #'floatp present))
        (coerce (mapcar (lambda (v) (and v (float v))) vals) 'vector)
        (coerce vals 'vector))))

(defun %xl-make-frame (rows col0 col1 header what)
  "The data frame of ROWS (see %XL-SHEET-ROWS) spanning columns COL0 to COL1 (NIL: the columns that have data); WHAT names the
sheet in error messages."
  (when (null rows) (error "Sheet ~A has no data in that part of the sheet" what))
  (let ((lo nil) (hi nil))
    (dolist (r rows)
      (dolist (c (cdr r))
        (when (or (null lo) (< (car c) lo)) (setq lo (car c)))
        (when (or (null hi) (> (car c) hi)) (setq hi (car c)))))
    (let* ((cmin (or col0 lo)) (cmax (or col1 hi)) (width (+ 1 (- cmax cmin))))
      (when (< width 1) (error "Sheet ~A has no data in that part of the sheet" what))
      (let* ((lines (mapcar (lambda (r)
                              (let ((v (make-array width :initial-element nil)))
                                (dolist (c (cdr r)) (setf (aref v (- (car c) cmin)) (cdr c)))
                                v))
                            rows))
             (names (if header
                        (loop for j from 0 below width
                              collect (let ((h (aref (car lines) j)))
                                        (cond ((null h) (format nil "V~D" (+ j 1))) ((stringp h) h) (t (format nil "~A" h)))))
                        (loop for j from 0 below width collect (format nil "V~D" (+ j 1)))))
             (data (if header (cdr lines) lines)))
        (make-dframe names (loop for j from 0 below width
                                 collect (%xl-column (mapcar (lambda (v) (aref v j)) data))))))))

(defun %xl-find-sheet (sheets sheet)
  "The (name . part) of SHEETS that SHEET (a 1-based number or a name) selects."
  (cond ((integerp sheet)
         (unless (and (>= sheet 1) (<= sheet (length sheets)))
           (error "There is no sheet number ~D: the workbook has ~D sheet~A" sheet (length sheets) (if (= (length sheets) 1) "" "s")))
         (nth (- sheet 1) sheets))
        ((stringp sheet)
         (or (find sheet sheets :key #'car :test #'string=)
             (find sheet sheets :key #'car :test #'string-equal)
             (error "There is no sheet named ~A; the sheets are ~A" sheet (%join-strings (mapcar #'car sheets) ", "))))
        (t (error "The sheet must be a number (1 is the first sheet) or a name, not ~S" sheet))))

(defun %xl-column-arg (x what)
  "The column number that X (a number, or letters like \"C\" or \"AB\") stands for; NIL for NIL."
  (cond ((null x) nil)
        ((and (integerp x) (>= x 1)) x)
        ((and (stringp x) (> (length x) 0) (every #'alpha-char-p x)) (values (%xl-ref x)))
        (t (error "~A must be a column number (1 is A) or letters such as \"C\", not ~S" what x))))

(defun %xl-row-arg (x what)
  (cond ((null x) nil)
        ((and (integerp x) (>= x 1)) x)
        (t (error "~A must be a row number (1 is the first row), not ~S" what x))))

(defun xlsx-sheet-names (path)
  "The names of the sheets of the Excel workbook PATH, in workbook order (the first is sheet number 1 for READ-XLSX)."
  (let* ((b (%xl-file-bytes path)) (dir (%xl-zip-directory b)))
    (mapcar #'car (%xl-sheet-list b dir))))

(defun read-xlsx (path &key (sheet 1) start-row end-row start-column end-column (header t))
  "Read a table from the Excel workbook PATH (an .xlsx file) into a data frame.
SHEET is the sheet number (1 is the first, the default) or the sheet's name; XLSX-SHEET-NAMES lists them.  START-ROW and END-ROW are
row numbers as Excel shows them (1 is the first row, and both are included) and pick out one table when a sheet has several; the
default is from the first row that has data to the last.  START-COLUMN and END-COLUMN do the same for columns, as numbers (1 is A) or
letters such as \"C\"; the default is the columns that have data.  When HEADER is true (the default) the first row read gives the
column names, otherwise the columns are called V1, V2, ....  Rows without any value are skipped.
Numbers become integers or floats (a column with a float in it is all floats), text stays text, and empty cells become NIL.  Dates
are Excel's day numbers.  Examples: (read-xlsx \"data.xlsx\"), (read-xlsx \"data.xlsx\" :sheet 2 :start-row 5 :end-row 40),
(read-xlsx \"data.xlsx\" :sheet \"Counts\" :start-row 3 :start-column \"B\" :end-column \"F\")."
  (let* ((row0 (or (%xl-row-arg start-row "START-ROW") 1)) (row1 (%xl-row-arg end-row "END-ROW"))
         (col0 (%xl-column-arg start-column "START-COLUMN")) (col1 (%xl-column-arg end-column "END-COLUMN")))
    (when (and row1 (< row1 row0)) (error "END-ROW (~D) is before START-ROW (~D)" row1 row0))
    (when (and col0 col1 (< col1 col0)) (error "END-COLUMN is before START-COLUMN"))
    (let* ((b (%xl-file-bytes path)) (dir (%xl-zip-directory b)) (entry (%xl-find-sheet (%xl-sheet-list b dir) sheet))
           (sst-entry (or (find "xl/sharedStrings.xml" dir :key #'car :test #'string=)
                          (find-if (lambda (e) (%xl-ends-with "sharedStrings.xml" (car e))) dir)))
           (sst (if sst-entry (%xl-shared-strings (%xl-part-text b dir (car sst-entry))) (vector)))
           (text (%xl-part-text b dir (cdr entry))))
      (unless text (error "The workbook has no part ~A for sheet ~A" (cdr entry) (car entry)))
      (%xl-make-frame (%xl-sheet-rows text sst row0 row1 (or col0 1) col1) col0 col1 header (car entry)))))
