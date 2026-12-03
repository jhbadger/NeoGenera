;;;; 03-nb-figures.lisp -- notebooks: keeping the pictures of results.
;;;;
;;;; A picture in a result pane is rows of placeholder characters tagged (:IMAGE key row); the pixels are only in memory.  To
;;;; save a result the notebook writes each picture to a PNG file in a directory beside the notebook (demo.md: demo_files/) and
;;;; leaves, in the saved text of the result, a marker at the place of every row of the picture:
;;;;
;;;;      4.2 ![](demo_files/img-1a2b3c4d-600x320.png#0/16/60)
;;;;
;;;; the text that stood beside the row (here a label of the y axis), then the marker for row 0 of 16, shown 60 columns wide.
;;;; Reading a notebook turns the markers back into pictures.  While a notebook is open its results refer to pictures by
;;;; number, ![](image:7#0/16/60), a number that stands for the picture in memory.  The same text feeds HTML and PDF export.

(in-package :cl)

(defvar *nb-images* (make-hash-table) "Picture number -> IMAGE, for the markers of results held in memory.")
(defvar *nb-image-numbers* (make-hash-table :test 'eq) "IMAGE -> its picture number.")
(defvar *nb-image-counter* 0)
(defvar *nb-image-names* (make-hash-table :test 'eq) "IMAGE -> the name of its PNG file (from its pixels).")
(defvar *nb-png-cache* (make-hash-table :test 'equal) "Path of a PNG file read -> IMAGE (one read per file).")

(defun nb-image-number (image)
  "The number that stands for IMAGE in the markers of results held in memory."
  (or (gethash image *nb-image-numbers*)
      (let ((n (setq *nb-image-counter* (+ 1 *nb-image-counter*))))
        (setf (gethash n *nb-images*) image (gethash image *nb-image-numbers*) n)
        n)))

(defun nb-image-file-name (image)
  "The file name PNG data of IMAGE is saved under: it comes from the pixels, so the same picture is always the same file."
  (or (gethash image *nb-image-names*)
      (setf (gethash image *nb-image-names*)
            (let ((a 1) (b 0) (px (image-pixels image)))
              (dotimes (i (length px)) (setq a (mod (+ a (char-code (char px i))) 65521) b (mod (+ b a) 65521)))
              (format nil "img-~8,'0X-~Dx~D.png" (+ (* b 65536) a) (image-width image) (image-height image))))))

;;; ---- the markers ------------------------------------------------------------------------------------------------------

(defun nb-image-marker (ref row rows cols)
  "The marker for row ROW of ROWS of the picture REF, COLS columns wide."
  (format nil "![](~A#~D/~D/~D)" ref row rows cols))

(defun nb-parse-image-line (line)
  "If LINE holds a picture marker: (values text-before ref row rows cols text-after); otherwise NIL."
  (let ((s (search "![](" line)))
    (when s
      (let* ((e (position #\) line :start (+ s 4))) (inner (and e (subseq line (+ s 4) e))) (h (and inner (position #\# inner :from-end t))))
        (when h
          (let* ((ref (subseq inner 0 h)) (parts (%split-string (subseq inner (+ h 1)) #\/)) (nums (mapcar (lambda (p) (parse-integer p :junk-allowed t)) parts)))
            (when (and (= (length nums) 3) (every #'integerp nums) (> (length ref) 0))
              (values (subseq line 0 s) ref (first nums) (second nums) (third nums) (subseq line (+ e 1))))))))))

(defun nb-image-line-p (line) (and (nb-parse-image-line line) t))

(defun %nb-seg-text (seg)
  "The saved text of segment SEG of a result pane: its text, or for a row of a picture the marker."
  (let ((style (seg-style seg)))
    (if (and (consp style) (eq (car style) :image))
        (let ((p (gethash (cadr style) *placements*)))
          (if p
              (nb-image-marker (format nil "image:~D" (nb-image-number (placement-image p))) (caddr style) (placement-rows p) (placement-cols p))
              "[image]"))
        (seg-text seg))))

;;; ---- finding pictures ---------------------------------------------------------------------------------------------------

(defun nb-resolve-image (ref dir)
  "The IMAGE that the marker reference REF stands for: a picture number (image:7) or a PNG file name relative to the directory
DIR.  NIL if there is none (no such number, the file is missing or cannot be read)."
  (cond ((and (> (length ref) 6) (string= (subseq ref 0 6) "image:"))
         (gethash (parse-integer ref :start 6 :junk-allowed t) *nb-images*))
        (t (let ((path (if (and (> (length ref) 0) (char= (char ref 0) #\/)) ref (%string-concat (or dir "") ref))))
             (or (gethash path *nb-png-cache*)
                 (and (probe-file path)
                      (let ((img (ignore-errors (read-png-file path)))) (when img (setf (gethash path *nb-png-cache*) img)) img)))))))

(defun %nb-live-output (text dir)
  "TEXT, the saved text of a result, with the picture markers that name files in DIR changed to picture numbers (for the pictures
that can be read)."
  (join-lines
   (mapcar (lambda (line)
             (multiple-value-bind (before ref row rows cols after) (nb-parse-image-line line)
               (let ((img (and ref (not (and (> (length ref) 6) (string= (subseq ref 0 6) "image:"))) (nb-resolve-image ref dir))))
                 (if img (%string-concat before (nb-image-marker (format nil "image:~D" (nb-image-number img)) row rows cols) after) line))))
           (split-lines text))))

(defun nb-load-output (ob text dir)
  "Fill the empty output buffer OB with the result TEXT: pictures where its markers can be resolved (against DIR), the rest as text."
  (dolist (line (split-lines text))
    (multiple-value-bind (before ref row rows cols after) (nb-parse-image-line line)
      (let ((img (and ref (nb-resolve-image ref dir))))
        (if img
            (let ((key (image-placement-key img cols rows)))
              (when (> (length before) 0) (ob-write ob before :normal nil))
              (ob-write ob (%image-row-text cols) (list :image key row) nil)
              (when (> (length after) 0) (ob-write ob after :normal nil)))
            (ob-write ob line :normal nil))
        (ob-write ob (string #\Newline) :normal nil)))))

;;; ---- saving -------------------------------------------------------------------------------------------------------------

(defun nb-files-directory (path)
  "The directory beside the notebook file PATH that holds its pictures: demo.md -> demo_files/ (with the trailing slash)."
  (%string-concat (cond ((%ends-with path ".markdown") (subseq path 0 (- (length path) 9)))
                        ((%ends-with path ".md") (subseq path 0 (- (length path) 3)))
                        (t path))
                  "_files/"))

(defun %nb-externalize-output (text path used)
  "TEXT with picture numbers changed to names of PNG files, which are written (to the directory beside PATH) if needed.  USED is a
list cell whose car collects the file names that were used."
  (let ((dir (nb-files-directory path)) (any nil))
    (let ((new (join-lines
                (mapcar (lambda (line)
                          (multiple-value-bind (before ref row rows cols after) (nb-parse-image-line line)
                            (let ((img (and ref (> (length ref) 6) (string= (subseq ref 0 6) "image:") (nb-resolve-image ref nil))))
                              (if img
                                  (let ((name (nb-image-file-name img)))
                                    (unless any (%make-directory dir) (setq any t))
                                    (unless (member name (car used) :test #'string=)
                                      (unless (probe-file (%string-concat dir name)) (write-png-file (%string-concat dir name) img))
                                      (setf (car used) (cons name (car used))))
                                    (%string-concat before
                                                    (nb-image-marker (%string-concat (path-filename (string-right-trim "/" dir)) "/" name) row rows cols)
                                                    after))
                                  line))))
                        (split-lines text)))))
      new)))

(defun nb-externalize-cells (path cells)
  "CELLS (a list) with the pictures in their results saved as PNG files beside the notebook file PATH and the markers changed to
refer to them.  The cells themselves are not changed.  Picture files of the notebook that no result uses any more are deleted."
  (let* ((used (list nil))
         (new (mapcar (lambda (c)
                        (if (and (eq (nbc-kind c) :code) (nbc-output c) (search "![](image:" (nbc-output c)))
                            (let ((copy (%make-nb-cell :kind :code :lang (nbc-lang c) :source (nbc-source c) :attrs (nbc-attrs c)
                                                       :output (%nb-externalize-output (nbc-output c) path used))))
                              copy)
                            c))
                      cells))
         (dir (nb-files-directory path)))
    ;; names of the files that the cells already refer to by name are kept too
    (dolist (c new)
      (when (and (eq (nbc-kind c) :code) (nbc-output c))
        (dolist (line (split-lines (nbc-output c)))
          (multiple-value-bind (before ref) (nb-parse-image-line line)
            (declare (ignore before))
            (when ref (let ((s (position #\/ ref :from-end t))) (setf (car used) (cons (if s (subseq ref (+ s 1)) ref) (car used)))))))))
    (when (probe-file dir)
      (dolist (e (ignore-errors (%directory dir)))
        (let ((n (car e)))
          (when (and (> (length n) 8) (string= (subseq n 0 4) "img-") (%ends-with n ".png") (not (member n (car used) :test #'string=)))
            (ignore-errors (delete-file (%string-concat dir n)))))))
    new))

;;; ---- results as lines and figures, for export -----------------------------------------------------------------------------

(defun nb-output-items (text)
  "The saved result TEXT as a list of items: (:TEXT line) for an ordinary line and (:FIGURE ref rows cols prefixes suffixes) for
the lines of one picture, the text beside each of its rows."
  (let ((items nil) (cur nil))
    (flet ((flush () (when cur
                       (setq items (cons (list :figure (nth 0 cur) (nth 1 cur) (nth 2 cur) (reverse (nth 3 cur)) (reverse (nth 4 cur))) items) cur nil))))
      (dolist (line (split-lines text))
        (multiple-value-bind (before ref row rows cols after) (nb-parse-image-line line)
          (cond ((null ref) (flush) (setq items (cons (list :text line) items)))
                ((and cur (string= (nth 0 cur) ref) (eql (nth 1 cur) rows) (eql row (length (nth 3 cur))))
                 (setf (nth 3 cur) (cons before (nth 3 cur)) (nth 4 cur) (cons after (nth 4 cur))))
                (t (flush) (setq cur (list ref rows cols (list before) (list after)))))))
      (flush))
    (nreverse items)))
