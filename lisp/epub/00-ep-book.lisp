;;;; 00-ep-book.lisp -- reading EPUB books: the container, the package (OPF), the table of contents and chapter text.
;;;;
;;;; An .epub file is a ZIP archive (the ZIP reader and INFLATE of math/61-xlsx.lisp do the unpacking) holding XHTML chapters, images and
;;;; a few XML files: META-INF/container.xml names the package file (.opf), whose manifest lists every part and whose spine gives the
;;;; reading order; the table of contents is an EPUB 3 navigation document or an EPUB 2 NCX file.
;;;;
;;;; EPUB-OPEN reads a book, EPUB-RENDER-CHAPTER turns one spine item into lines of text sized for a window, plus the places where
;;;; images go (the window draws them over reserved rows) and the places the chapter's anchors (#id targets) are.  Everything here
;;;; is %EP- except those two and the accessors; the window is in 20-ep-window.lisp, image decoding in 10-ep-image.lisp.

(in-package :cl)

(defstruct (epub (:constructor %make-epub) (:copier nil))
  path bytes zip (title "") (author "") (spine nil) (toc nil) (images (make-hash-table :test 'equal)) (infos (make-hash-table :test 'equal)))

(defstruct (epage (:constructor %make-epage) (:copier nil))
  "One rendered chapter: LINES (strings), PLACEMENTS ((line rows cols path alt) ...) and ANCHORS ((id . line) ...)."
  lines placements anchors)

(defmethod print-object ((b epub) stream)
  (format stream "#<EPUB ~A, ~D chapters>" (epub-title b) (length (epub-spine b))))

;;; ---- small string and path helpers ---------------------------------------------------------------------------------------------

(defun %ep-space-p (c) (or (char= c #\Space) (char= c #\Tab) (char= c #\Newline) (char= c #\Return)))

(defun %ep-collapse (s)
  "S with every run of white space turned into one space and the ends trimmed."
  (let ((out (make-string-output-stream)) (pending nil) (started nil))
    (dotimes (i (length s))
      (let ((c (char s i)))
        (if (%ep-space-p c)
            (when started (setq pending t))
            (progn (when pending (write-char #\Space out) (setq pending nil))
                   (write-char c out) (setq started t)))))
    (get-output-stream-string out)))

(defun %ep-spaces (n) (make-string (max 0 n) :initial-element #\Space))

(defun %ep-dir-of (path) (let ((p (position #\/ path :from-end t))) (if p (subseq path 0 (+ p 1)) "")))

(defun %ep-normalize (path)
  "PATH with . and .. segments resolved and doubled slashes removed."
  (let ((out nil))
    (dolist (seg (%split-string path #\/))
      (cond ((or (string= seg "") (string= seg ".")))
            ((string= seg "..") (when out (setq out (cdr out))))
            (t (setq out (cons seg out)))))
    (%join-strings (reverse out) "/")))

(defun %ep-hex-value (c) (position (char-downcase c) "0123456789abcdef"))

(defun %ep-percent-decode (s)
  (if (not (position #\% s))
      s
      (let ((out (make-string-output-stream)) (i 0) (n (length s)))
        (loop (when (>= i n) (return))
              (let ((c (char s i)))
                (if (and (char= c #\%) (<= (+ i 3) n) (%ep-hex-value (char s (+ i 1))) (%ep-hex-value (char s (+ i 2))))
                    (progn (write-char (code-char (+ (* 16 (%ep-hex-value (char s (+ i 1)))) (%ep-hex-value (char s (+ i 2))))) out)
                           (setq i (+ i 3)))
                    (progn (write-char c out) (setq i (+ i 1))))))
        (get-output-stream-string out))))

(defun %ep-resolve (dir href)
  "The archive path HREF (as written in a file in directory DIR) names, and its #fragment: (values path fragment)."
  (let* ((hash (position #\# href)) (frag (and hash (subseq href (+ hash 1))))
         (p (%ep-percent-decode (if hash (subseq href 0 hash) href))))
    (values (%ep-normalize (if (and (> (length p) 0) (char= (char p 0) #\/)) p (%string-concat dir p)))
            (and frag (> (length frag) 0) (%ep-percent-decode frag)))))

(defun %ep-ends-with (suffix s) (%xl-ends-with suffix s))
(defun %ep-has (needle s) (and s (search needle s) t))
(defun %ep-in (name names) (member name names :test #'string=))

;;; ---- the archive -------------------------------------------------------------------------------------------------------------------

(defun epub-entry (book path)
  "The ZIP directory entry of PATH in BOOK (the name may differ in case), or NIL."
  (let ((dir (epub-zip book)))
    (or (find path dir :key #'car :test #'string=)
        (find path dir :key #'car :test #'string-equal))))

(defun epub-part-bytes (book path)
  "The bytes of the archive part PATH, or NIL if the book has no such part."
  (let ((e (epub-entry book path)))
    (and e (%xl-zip-extract (epub-bytes book) e))))

;;; ---- repairing text that was encoded twice ---------------------------------------------------------------------------------------

(defvar *ep-cp1252*
  '((#x20AC . #x80) (#x201A . #x82) (#x0192 . #x83) (#x201E . #x84) (#x2026 . #x85) (#x2020 . #x86) (#x2021 . #x87) (#x02C6 . #x88)
    (#x2030 . #x89) (#x0160 . #x8A) (#x2039 . #x8B) (#x0152 . #x8C) (#x017D . #x8E) (#x2018 . #x91) (#x2019 . #x92) (#x201C . #x93)
    (#x201D . #x94) (#x2022 . #x95) (#x2013 . #x96) (#x2014 . #x97) (#x02DC . #x98) (#x2122 . #x99) (#x0161 . #x9A) (#x203A . #x9B)
    (#x0153 . #x9C) (#x017E . #x9E) (#x0178 . #x9F))
  "Characters Windows-1252 has where ISO 8859-1 has controls, with their byte values.")

(defun %ep-code-byte (c)
  "The byte a character code stands for when text was read as Windows-1252 / Latin-1 by mistake, or NIL for other characters."
  (cond ((and (>= c 128) (<= c 255)) c)
        ((>= c 256) (cdr (assoc c *ep-cp1252*)))
        (t nil)))

(defun %ep-suspect-p (s)
  "True if S has a character that could start a UTF-8 sequence followed by one that could continue it (the look of text that was
encoded twice), or a no-break space."
  (let ((n (length s)) (i 0))
    (loop (when (>= i n) (return nil))
          (let* ((a (char-code (char s i))) (lead (%ep-code-byte a)))
            (when (= a 160) (return t))
            (when (and lead (>= lead #xC2) (<= lead #xF4) (< (+ i 1) n))
              (let ((b (%ep-code-byte (char-code (char s (+ i 1))))))
                (when (and b (>= b #x80) (<= b #xBF)) (return t)))))
          (setq i (+ i 1)))))

(defun %ep-fix-text (s)
  "S with UTF-8 text that was decoded as Windows-1252 or Latin-1 and encoded again (an a-circumflex for an apostrophe, A-circumflex
before a no-break space) turned back into what it was, and no-break spaces made plain spaces.  Text that is fine is returned as it is."
  (if (not (%ep-suspect-p s))
      s
      (let* ((codes (map 'vector #'char-code s)) (m (length codes)) (k 0) (out (make-string-output-stream)))
        (loop
          (when (>= k m) (return))
          (let* ((c (aref codes k)) (lead (%ep-code-byte c))
                 (len (cond ((null lead) 1) ((and (>= lead #xC2) (<= lead #xDF)) 2) ((and (>= lead #xE0) (<= lead #xEF)) 3)
                            ((and (>= lead #xF0) (<= lead #xF4)) 4) (t 1)))
                 (ok (and (> len 1) (<= (+ k len) m))))
            (when ok
              (dotimes (j (- len 1))
                (let ((b (%ep-code-byte (aref codes (+ k 1 j))))) (unless (and b (>= b #x80) (<= b #xBF)) (setq ok nil)))))
            (if ok
                (let ((cp (logand lead (case len (2 #x1F) (3 #x0F) (t #x07)))))
                  (dotimes (j (- len 1)) (setq cp (+ (* cp 64) (logand (%ep-code-byte (aref codes (+ k 1 j))) #x3F))))
                  (write-char (if (= cp 160) #\Space (code-char cp)) out)
                  (setq k (+ k len)))
                (progn (write-char (if (= c 160) #\Space (code-char c)) out) (setq k (+ k 1))))))
        (get-output-stream-string out))))

(defun %ep-decode-utf8 (bytes start end)
  "The string of the UTF-8 text BYTES[START,END); a byte that is not part of a valid sequence stands for the Latin-1 character."
  (let ((out (make-string-output-stream)) (i start))
    (loop
      (when (>= i end) (return))
      (let* ((b (aref bytes i))
             (len (cond ((< b #x80) 1) ((and (>= b #xC2) (<= b #xDF)) 2) ((and (>= b #xE0) (<= b #xEF)) 3) ((and (>= b #xF0) (<= b #xF4)) 4) (t 1)))
             (ok (and (> len 1) (<= (+ i len) end))))
        (when ok
          (dotimes (j (- len 1)) (let ((c (aref bytes (+ i 1 j)))) (unless (and (>= c #x80) (<= c #xBF)) (setq ok nil)))))
        (if ok
            (let ((cp (logand b (case len (2 #x1F) (3 #x0F) (t #x07)))))
              (dotimes (j (- len 1)) (setq cp (+ (* cp 64) (logand (aref bytes (+ i 1 j)) #x3F))))
              (write-char (code-char cp) out)
              (setq i (+ i len)))
            (progn (write-char (code-char b) out) (setq i (+ i 1))))))
    (get-output-stream-string out)))

(defun epub-part-text (book path)
  "The text of the archive part PATH (without a byte order mark, repaired if it was encoded twice), or NIL."
  (let ((bytes (epub-part-bytes book path)))
    (and bytes
         (let ((n (length bytes)))
           (%ep-fix-text (%ep-decode-utf8 bytes (if (and (>= n 3) (= (aref bytes 0) #xEF) (= (aref bytes 1) #xBB) (= (aref bytes 2) #xBF)) 3 0) n))))))

;;; ---- the package: title, manifest, spine -------------------------------------------------------------------------------------------

(defun %ep-scan-rootfile (text)
  (let ((path nil))
    (%xl-scan text (lambda (kind name attrs)
                     (when (and (eq kind :start) (string= name "rootfile") (null path))
                       (setq path (%xl-attr attrs "full-path")))
                     nil))
    path))

(defun %ep-parse-opf (text)
  "(values title author manifest spine-ids toc-id): MANIFEST is a list of (id href media-type properties)."
  (let ((title nil) (author nil) (manifest nil) (spine nil) (toc-id nil) (collect nil) (acc ""))
    (%xl-scan text
              (lambda (kind name attrs)
                (cond ((eq kind :start)
                       (cond ((and (string= name "title") (null title)) (setq collect :title acc ""))
                             ((and (string= name "creator") (null author)) (setq collect :author acc ""))
                             ((string= name "item")
                              (setq manifest (cons (list (%xl-attr attrs "id") (%xl-attr attrs "href") (or (%xl-attr attrs "media-type") "")
                                                         (or (%xl-attr attrs "properties") ""))
                                                   manifest)))
                             ((string= name "spine") (setq toc-id (%xl-attr attrs "toc")))
                             ((string= name "itemref") (when (%xl-attr attrs "idref") (setq spine (cons (%xl-attr attrs "idref") spine))))))
                      ((eq kind :text) (when collect (setq acc (%string-concat acc name))))
                      ((eq kind :end)
                       (when (and collect (or (string= name "title") (string= name "creator")))
                         (if (eq collect :title) (setq title (%ep-collapse acc)) (setq author (%ep-collapse acc)))
                         (setq collect nil))))
                nil))
    (values (or title "") (or author "") (nreverse manifest) (nreverse spine) toc-id)))

;;; ---- the table of contents ---------------------------------------------------------------------------------------------------------

(defun %ep-parse-nav (text accept-any)
  "The entries (depth title href) of the EPUB 3 navigation document TEXT; ACCEPT-ANY takes the first <nav> whatever its type."
  (let ((entries nil) (in-nav nil) (done nil) (depth 0) (href nil) (acc "") (collecting nil))
    (%xl-scan text
              (lambda (kind name attrs)
                (cond (done nil)
                      ((eq kind :start)
                       (cond ((string= name "nav")
                              (when (null in-nav)
                                (let ((ty (or (%xl-attr attrs "epub:type") (%xl-attr attrs "type"))))
                                  (when (or accept-any (%ep-has "toc" ty)) (setq in-nav t depth 0)))))
                             ((and in-nav (string= name "ol")) (setq depth (+ depth 1)))
                             ((and in-nav (string= name "a")) (setq href (%xl-attr attrs "href") acc "" collecting t))))
                      ((eq kind :text) (when collecting (setq acc (%string-concat acc " " name))))
                      ((eq kind :end)
                       (cond ((and in-nav (string= name "a") collecting)
                              (setq collecting nil)
                              (let ((title (%ep-collapse acc)))
                                (when (and href (> (length title) 0))
                                  (setq entries (cons (list (max 0 (- depth 1)) title href) entries)))))
                             ((and in-nav (string= name "ol")) (setq depth (- depth 1)))
                             ((and in-nav (string= name "nav")) (setq in-nav nil done t)))))
                nil))
    (nreverse entries)))

(defun %ep-parse-ncx (text)
  "The entries (depth title href) of the EPUB 2 NCX table of contents TEXT."
  (let ((entries nil) (depth 0) (title "") (in-label nil) (collecting nil) (acc ""))
    (%xl-scan text
              (lambda (kind name attrs)
                (cond ((eq kind :start)
                       (cond ((string= name "navPoint") (setq depth (+ depth 1) title ""))
                             ((string= name "navLabel") (setq in-label t))
                             ((and in-label (string= name "text")) (setq collecting t acc ""))
                             ((string= name "content")
                              (let ((src (%xl-attr attrs "src")))
                                (when (and src (> (length title) 0))
                                  (setq entries (cons (list (max 0 (- depth 1)) title src) entries)))))))
                      ((eq kind :text) (when collecting (setq acc (%string-concat acc " " name))))
                      ((eq kind :end)
                       (cond ((string= name "navPoint") (setq depth (- depth 1)))
                             ((string= name "navLabel") (setq in-label nil))
                             ((and collecting (string= name "text")) (setq collecting nil title (%ep-collapse acc))))))
                nil))
    (nreverse entries)))

(defun %ep-spine-index (book path)
  (position path (epub-spine book) :test #'string-equal))

(defun %ep-resolve-toc (book entries toc-dir)
  "ENTRIES (depth title href) as (depth title spine-index fragment); entries that point outside the spine are dropped."
  (let ((acc nil))
    (dolist (e entries)
      (multiple-value-bind (path frag) (%ep-resolve toc-dir (third e))
        (let ((i (%ep-spine-index book path)))
          (when i (setq acc (cons (list (first e) (second e) i frag) acc))))))
    (nreverse acc)))

;;; ---- opening a book ----------------------------------------------------------------------------------------------------------------

(defun epub-open (path)
  "Read the EPUB file PATH: an EPUB structure with a title, an author, the SPINE (archive paths of the chapters, in reading order) and
the table of contents TOC, a list of (depth title spine-index fragment)."
  (let* ((bytes (%xl-file-bytes path))
         (zip (mapcar (lambda (e) (cons (%ep-decode-utf8 (map 'vector #'char-code (car e)) 0 (length (car e))) (cdr e)))   ; names are UTF-8
                      (handler-case (%xl-zip-directory bytes) (error () (error "~A is not an EPUB file (it is not a ZIP archive)" path)))))
         (book (%make-epub :path path :bytes bytes :zip zip))
         (container (epub-part-text book "META-INF/container.xml"))
         (opf-path (or (and container (%ep-scan-rootfile container))
                       (car (find-if (lambda (e) (%ep-ends-with ".opf" (car e))) zip)))))
    (unless opf-path (error "~A is not an EPUB file (no package document)" path))
    (let ((opf (epub-part-text book opf-path)) (opf-dir (%ep-dir-of opf-path)))
      (unless opf (error "The package document ~A is missing from ~A" opf-path path))
      (multiple-value-bind (title author manifest spine-ids toc-id) (%ep-parse-opf opf)
        (setf (epub-title book) (if (> (length title) 0) title (path-filename path)) (epub-author book) author)
        (let ((spine nil))
          (dolist (id spine-ids)
            (let ((item (find id manifest :key #'first :test #'equal)))
              (when (and item (second item) (or (%ep-has "html" (third item)) (%ep-has "xml" (third item))))
                (setq spine (cons (values (%ep-resolve opf-dir (second item))) spine)))))
          (setf (epub-spine book) (nreverse spine)))
        (let* ((nav-item (find-if (lambda (m) (%ep-has "nav" (fourth m))) manifest))
               (ncx-item (or (and toc-id (find toc-id manifest :key #'first :test #'equal))
                             (find-if (lambda (m) (%ep-has "ncx" (third m))) manifest)))
               (entries nil) (toc-dir opf-dir))
          (when nav-item
            (let* ((p (values (%ep-resolve opf-dir (second nav-item)))) (text (epub-part-text book p)))
              (when text
                (setq toc-dir (%ep-dir-of p)
                      entries (or (%ep-parse-nav text nil) (%ep-parse-nav text t))))))
          (when (and (null entries) ncx-item (second ncx-item))
            (let* ((p (values (%ep-resolve opf-dir (second ncx-item)))) (text (epub-part-text book p)))
              (when text (setq toc-dir (%ep-dir-of p) entries (%ep-parse-ncx text)))))
          (setf (epub-toc book) (%ep-resolve-toc book entries toc-dir))
          (when (null (epub-toc book))
            (let ((i 0))
              (setf (epub-toc book)
                    (mapcar (lambda (p) (setq i (+ i 1)) (list 0 (format nil "Section ~D (~A)" i (path-filename p)) (- i 1) nil))
                            (epub-spine book)))))))
      (when (null (epub-spine book)) (error "~A has no readable chapters" path))
      book)))

(defun epub-chapter-title (book index)
  "The table-of-contents title of chapter INDEX (the first entry that points into it), or its file name."
  (let ((e (find index (epub-toc book) :key #'third)))
    (if e (second e) (path-filename (nth index (epub-spine book))))))

