;;;; 02-nb-png.lisp -- notebooks: writing and reading PNG files, and base64.
;;;;
;;;; A notebook keeps the pictures of its results as PNG files beside the notebook.  The writer filters each row with "Sub" and
;;;; compresses with a fixed-Huffman deflate that finds runs (the same bytes as the one before, or as in the row above), which
;;;; shrinks the flat areas of a graph to almost nothing and needs no tables.  The reader understands what the writer makes
;;;; (and uncompressed, stored-block PNGs): 8-bit RGB, any of the five row filters.  Images are IMAGE structures (05-graphics).

(in-package :cl)

;;; ---- checksums -------------------------------------------------------------------------------------------------------

(defvar *png-crc-table*
  (let ((tbl (make-array 256 :initial-element 0)))
    (dotimes (n 256)
      (let ((c n))
        (dotimes (k 8) (setq c (if (= 1 (logand c 1)) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (svref tbl n) c)))
    tbl)
  "The table for CRC-32.")

(defun png-crc32 (bytes &optional (start 0) (end (length bytes)))
  "The CRC-32 of BYTES (a vector of integers 0-255) from START to END."
  (let ((c #xFFFFFFFF))
    (do ((i start (+ i 1))) ((>= i end))
      (setq c (logxor (svref *png-crc-table* (logand (logxor c (aref bytes i)) 255)) (ash c -8))))
    (logxor c #xFFFFFFFF)))

(defun png-adler32 (bytes)
  "The Adler-32 checksum of BYTES."
  (let ((a 1) (b 0))
    (dotimes (i (length bytes))
      (setq a (mod (+ a (aref bytes i)) 65521) b (mod (+ b a) 65521)))
    (+ (* b 65536) a)))

;;; ---- growable byte buffers ------------------------------------------------------------------------------------------

(defun %png-buffer () (make-array 4096 :adjustable t :fill-pointer 0))
(defun %png-put (buf byte) (vector-push-extend byte buf))
(defun %png-put32 (buf n) (%png-put buf (logand (ash n -24) 255)) (%png-put buf (logand (ash n -16) 255)) (%png-put buf (logand (ash n -8) 255)) (%png-put buf (logand n 255)))
(defun %png-put-bytes (buf bytes) (dotimes (i (length bytes)) (%png-put buf (aref bytes i))))

;;; ---- deflate (fixed Huffman, run matches) ------------------------------------------------------------------------

(defvar *png-length-base* #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defvar *png-length-extra* #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defvar *png-dist-base* #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577))
(defvar *png-dist-extra* #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))

(defun %png-reverse-bits (value nbits)
  (let ((r 0)) (dotimes (i nbits) (setq r (logior (ash r 1) (logand (ash value (- i)) 1)))) r))

(defun %png-fixed-code (sym)
  "(values code bits) of the fixed Huffman code of literal/length symbol SYM."
  (cond ((< sym 144) (values (+ #x30 sym) 8))
        ((< sym 256) (values (+ #x190 (- sym 144)) 9))
        ((< sym 280) (values (- sym 256) 7))
        (t (values (+ #xC0 (- sym 280)) 8))))

(defun png-deflate (data stride)
  "DATA (a vector of bytes) as a zlib stream of one fixed-Huffman block.  Runs are found at distance 1 and at STRIDE (a row
of the image, when DATA is rows of pixels; 0 for none)."
  (let ((out (%png-buffer)) (bitbuf 0) (bitcount 0) (n (length data)) (i 0))
    (labels ((put-bits (value nbits)
               (setq bitbuf (logior bitbuf (ash value bitcount)) bitcount (+ bitcount nbits))
               (loop (when (< bitcount 8) (return))
                     (%png-put out (logand bitbuf 255)) (setq bitbuf (ash bitbuf -8) bitcount (- bitcount 8))))
             (put-sym (sym) (multiple-value-bind (code bits) (%png-fixed-code sym) (put-bits (%png-reverse-bits code bits) bits)))
             (match-length (d)
               (let ((m 0))
                 (loop (if (and (< m 258) (< (+ i m) n) (= (aref data (+ i m)) (aref data (+ (- i d) m)))) (setq m (+ m 1)) (return)))
                 m)))
      (%png-put out #x78) (%png-put out #x01)
      (put-bits 1 1) (put-bits 1 2)                              ; final block, fixed Huffman
      (loop
        (when (>= i n) (return))
        (let ((best 0) (bestd 0))
          (dolist (d (list 1 stride))
            (when (and (> d 0) (<= d i) (<= d 32768))
              (let ((m (match-length d))) (when (> m best) (setq best m bestd d)))))
          (if (>= best 3)
              (let ((li 28) (di 29))
                (loop (if (<= (svref *png-length-base* li) best) (return) (setq li (- li 1))))
                (loop (if (<= (svref *png-dist-base* di) bestd) (return) (setq di (- di 1))))
                (put-sym (+ 257 li)) (put-bits (- best (svref *png-length-base* li)) (svref *png-length-extra* li))
                (put-bits (%png-reverse-bits di 5) 5) (put-bits (- bestd (svref *png-dist-base* di)) (svref *png-dist-extra* di))
                (setq i (+ i best)))
              (progn (put-sym (aref data i)) (setq i (+ i 1))))))
      (put-sym 256)
      (when (> bitcount 0) (%png-put out (logand bitbuf 255)))
      (%png-put32 out (png-adler32 data))
      out)))

;;; ---- inflate -------------------------------------------------------------------------------------------------------------

(defun png-inflate (bytes start)
  "The data of the zlib stream in BYTES that starts at START (a fixed-Huffman or stored-block deflate stream): a byte vector."
  (let ((pos (+ start 2)) (bitpos 0) (out (%png-buffer)) (len (length bytes)))
    (labels ((bit ()
               (when (>= pos len) (error "The PNG data ends too soon"))
               (let ((b (logand (ash (aref bytes pos) (- bitpos)) 1)))
                 (setq bitpos (+ bitpos 1))
                 (when (= bitpos 8) (setq bitpos 0 pos (+ pos 1)))
                 b))
             (bits (n) (let ((v 0)) (dotimes (i n) (setq v (logior v (ash (bit) i)))) v))
             (code-bits (n) (let ((v 0)) (dotimes (i n) (setq v (logior (ash v 1) (bit)))) v))
             (symbol ()
               (let ((v (code-bits 7)))
                 (if (<= v 23)
                     (+ 256 v)
                     (let ((v8 (logior (ash v 1) (bit))))
                       (cond ((<= #x30 v8 #xBF) (- v8 #x30))
                             ((<= #xC0 v8 #xC7) (+ 280 (- v8 #xC0)))
                             (t (let ((v9 (logior (ash v8 1) (bit)))) (+ 144 (- v9 #x190)))))))))
             (copy-run (d m)
               (let ((from (- (length out) d)))
                 (when (< from 0) (error "The PNG data is damaged"))
                 (dotimes (k m) (%png-put out (aref out (+ from k)))))))
      (loop
        (let ((final (bit)) (type (bits 2)))
          (cond ((= type 0)
                 (when (> bitpos 0) (setq bitpos 0 pos (+ pos 1)))
                 (let ((n (+ (aref bytes pos) (* 256 (aref bytes (+ pos 1))))))
                   (setq pos (+ pos 4))
                   (dotimes (k n) (%png-put out (aref bytes (+ pos k))))
                   (setq pos (+ pos n))))
                ((= type 1)
                 (loop
                   (let ((sym (symbol)))
                     (cond ((< sym 256) (%png-put out sym))
                           ((= sym 256) (return))
                           (t (let* ((li (- sym 257)) (m (+ (svref *png-length-base* li) (bits (svref *png-length-extra* li))))
                                     (di (code-bits 5)) (d (+ (svref *png-dist-base* di) (bits (svref *png-dist-extra* di)))))
                                (copy-run d m)))))))
                (t (error "This PNG file uses a compression the notebook cannot read (only its own files and uncompressed ones)")))
          (when (= final 1) (return))))
      out)))

;;; ---- PNG files ----------------------------------------------------------------------------------------------------------

(defun %png-chunk (buf type data)
  (let ((body (%png-buffer)))
    (dotimes (i 4) (%png-put body (char-code (char type i))))
    (%png-put-bytes body data)
    (%png-put32 buf (length data))
    (%png-put-bytes buf body)
    (%png-put32 buf (png-crc32 body))))

(defun %png-filtered-rows (image)
  "The rows of IMAGE with the Sub filter, each preceded by its filter byte: a byte vector."
  (let* ((w (image-width image)) (h (image-height image)) (px (image-pixels image)) (rowlen (* 3 w))
         (out (make-array (* h (+ 1 rowlen)) :initial-element 0)) (o 0))
    (dotimes (y h)
      (setf (svref out o) 1) (setq o (+ o 1))
      (let ((base (* y rowlen)))
        (dotimes (x rowlen)
          (let ((cur (char-code (char px (+ base x)))) (left (if (>= x 3) (char-code (char px (+ base x -3))) 0)))
            (setf (svref out o) (logand (- cur left) 255)) (setq o (+ o 1))))))
    out))

(defun png-encode-image (image)
  "IMAGE as the bytes of a PNG file (a vector of integers 0-255)."
  (let* ((w (image-width image)) (h (image-height image)) (buf (%png-buffer)) (ihdr (%png-buffer)))
    (dolist (b '(137 80 78 71 13 10 26 10)) (%png-put buf b))
    (%png-put32 ihdr w) (%png-put32 ihdr h)
    (dolist (b '(8 2 0 0 0)) (%png-put ihdr b))
    (%png-chunk buf "IHDR" ihdr)
    (%png-chunk buf "IDAT" (png-deflate (%png-filtered-rows image) (+ 1 (* 3 w))))
    (%png-chunk buf "IEND" (vector))
    buf))

(defun %png-u32 (bytes i) (+ (* (aref bytes i) 16777216) (* (aref bytes (+ i 1)) 65536) (* (aref bytes (+ i 2)) 256) (aref bytes (+ i 3))))

(defun png-decode-image (bytes)
  "The IMAGE in the PNG file BYTES (8-bit RGB only)."
  (unless (and (> (length bytes) 33) (= (aref bytes 0) 137) (= (aref bytes 1) 80) (= (aref bytes 2) 78) (= (aref bytes 3) 71))
    (error "This is not a PNG file"))
  (let ((pos 8) (w 0) (h 0) (idat (%png-buffer)))
    (loop
      (when (>= (+ pos 8) (length bytes)) (return))
      (let* ((n (%png-u32 bytes pos)) (type (coerce (list (code-char (aref bytes (+ pos 4))) (code-char (aref bytes (+ pos 5)))
                                                          (code-char (aref bytes (+ pos 6))) (code-char (aref bytes (+ pos 7)))) 'string))
             (data (+ pos 8)))
        (cond ((string= type "IHDR")
               (setq w (%png-u32 bytes data) h (%png-u32 bytes (+ data 4)))
               (unless (and (= (aref bytes (+ data 8)) 8) (= (aref bytes (+ data 9)) 2) (= (aref bytes (+ data 12)) 0))
                 (error "The notebook can read only 8-bit RGB PNG files without interlacing")))
              ((string= type "IDAT") (dotimes (k n) (%png-put idat (aref bytes (+ data k)))))
              ((string= type "IEND") (return)))
        (setq pos (+ data n 4))))
    (when (or (= w 0) (= h 0)) (error "The PNG file has no image"))
    (let* ((raw (png-inflate idat 0)) (rowlen (* 3 w)) (image (make-image w h)) (px (image-pixels image))
           (prev (make-array rowlen :initial-element 0)) (cur (make-array rowlen :initial-element 0)) (o 0))
      (dotimes (y h)
        (let ((filter (aref raw o)))
          (setq o (+ o 1))
          (dotimes (x rowlen)
            (let* ((v (aref raw (+ o x))) (a (if (>= x 3) (svref cur (- x 3)) 0)) (b (svref prev x)) (c (if (>= x 3) (svref prev (- x 3)) 0)))
              (setf (svref cur x)
                    (logand (case filter
                              (0 v) (1 (+ v a)) (2 (+ v b)) (3 (+ v (floor (+ a b) 2)))
                              (4 (let* ((p (- (+ a b) c)) (pa (abs (- p a))) (pb (abs (- p b))) (pc (abs (- p c))))
                                   (+ v (cond ((and (<= pa pb) (<= pa pc)) a) ((<= pb pc) b) (t c)))))
                              (t (error "The PNG file uses an unknown row filter")))
                            255))))
          (setq o (+ o rowlen))
          (dotimes (x rowlen) (setf (char px (+ (* y rowlen) x)) (code-char (svref cur x))))
          (let ((tmp prev)) (setq prev cur cur tmp))))
      (setf (image-cell-colors image) nil)
      image)))

(defun write-png-file (path image)
  "Write IMAGE to the file PATH as a PNG."
  (let ((bytes (png-encode-image image)))
    (with-open-file (o path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede :if-does-not-exist :create)
      (dotimes (i (length bytes)) (write-byte (aref bytes i) o)))
    path))

(defun read-png-file (path)
  "The IMAGE in the PNG file PATH, of any colour type but not interlaced; what is transparent becomes white."
  (let ((bytes (%png-buffer)))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (loop (let ((b (read-byte in nil nil))) (if b (%png-put bytes b) (return)))))
    (%ep-png-decode bytes 1)))                          ; the EPUB reader's decoder, which knows every kind of PNG

;;; ---- base64 -------------------------------------------------------------------------------------------------------------

(defvar *base64-alphabet* "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun base64-encode-bytes (bytes)
  "BYTES (a vector of integers 0-255) as a base64 string."
  (let ((out (make-string-output-stream)) (n (length bytes)) (i 0))
    (loop
      (when (>= i n) (return))
      (let* ((b0 (aref bytes i)) (b1 (if (< (+ i 1) n) (aref bytes (+ i 1)) 0)) (b2 (if (< (+ i 2) n) (aref bytes (+ i 2)) 0))
             (v (+ (* b0 65536) (* b1 256) b2)))
        (write-char (char *base64-alphabet* (logand (ash v -18) 63)) out)
        (write-char (char *base64-alphabet* (logand (ash v -12) 63)) out)
        (write-char (if (< (+ i 1) n) (char *base64-alphabet* (logand (ash v -6) 63)) #\=) out)
        (write-char (if (< (+ i 2) n) (char *base64-alphabet* (logand v 63)) #\=) out)
        (setq i (+ i 3))))
    (get-output-stream-string out)))
