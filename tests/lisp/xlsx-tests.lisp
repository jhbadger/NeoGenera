;;;; xlsx-tests.lisp -- READ-XLSX: Excel workbooks into data frames.  The fixtures are tests/data/tiny.xlsx (written by openpyxl: three
;;;; sheets, three tables on the first, a 400-row sheet whose deflated XML uses dynamic Huffman blocks) and tests/data/handmade.xlsx
;;;; (shared and inline strings, booleans, errors, entities, rows and cells without references, a stored part, an absolute
;;;; relationship target).  tests/data/make_xlsx_fixtures.py regenerates both.  (Loaded after math-tests.lisp: uses NEAR.)

(in-package :cl)

(defun %xl-t-path (name) (%string-concat "tests/data/" name))
(defun %xl-t-col (d name) (coerce (df-col d name) 'list))
(defun %xl-t-near (expected got) (and (= (length expected) (length got)) (every (lambda (a b) (if (and a b) (near a b) (eq a b))) expected got)))
(defun %xl-t-error (&rest args)
  (handler-case (progn (apply #'read-xlsx args) "no error") (error (e) (princ-to-string e))))

(deftest xlsx-inflate-block-types
  ;; raw deflate streams for "hello": a stored block and a fixed-Huffman block (zlib's output); dynamic blocks are in the Big sheet
  (is-equal '(104 101 108 108 111) (coerce (%xl-inflate #(1 5 0 #xfa #xff 104 101 108 108 111) 0 5) 'list))
  (is-equal '(104 101 108 108 111) (coerce (%xl-inflate #(#xcb #x48 #xcd #xc9 #xc9 #x07 #x00) 0 5) 'list))
  ;; "aaaaaaaaaa": a literal and one length/distance pair (distance 1 overlapping copy)
  (is-equal '(97 97 97 97 97 97 97 97 97 97) (coerce (%xl-inflate #(#x4b #x4c #x84 #x01 #x00) 0 10) 'list))
  (signals-error (%xl-inflate #(#xcb #x48) 0 5))
  (is (search "not an .xlsx" (%xl-t-error (%xl-t-path "tiny.fa")))))

(deftest xlsx-sheet-names
  (is-equal '("Samples" "Counts" "Big") (xlsx-sheet-names (%xl-t-path "tiny.xlsx")))
  (is-equal '("First" "Second one") (xlsx-sheet-names (%xl-t-path "handmade.xlsx"))))

(deftest xlsx-the-first-sheet-by-default
  ;; all of the Samples sheet: tables 1 and 3 side by side (column E empty), table 2 below; blank rows 7-9 are skipped
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx"))))
    (is (dframe-p d))
    (is-equal '("Sample" "Count" "Ratio" "Note" "V5" "Key" "Val") (df-names d))
    (is-equal 9 (df-nrow d))
    (is-equal '("S1" "S2" "S3") (subseq (%xl-t-col d "Sample") 0 3))
    (is-equal '(10 20 30) (subseq (%xl-t-col d "Count") 0 3))
    (is-equal '(nil nil nil nil nil nil nil nil nil) (%xl-t-col d "V5")))
  (is-equal (df-names (read-xlsx (%xl-t-path "tiny.xlsx"))) (df-names (read-xlsx (%xl-t-path "tiny.xlsx") :sheet 1))))

(deftest xlsx-row-ranges
  ;; table 1: rows 1-6, columns A-D
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :end-row 6 :end-column 4)))
    (is-equal '("Sample" "Count" "Ratio" "Note") (df-names d))
    (is-equal 5 (df-nrow d))
    (is-equal '("S1" "S2" "S3" "S4" "S5") (%xl-t-col d "Sample"))
    (is-equal '(10 20 30 nil 50) (%xl-t-col d "Count"))
    (is (%xl-t-near '(0.5 1.5 2.25 3.0 4.0) (%xl-t-col d "Ratio")))
    (is (every #'floatp (%xl-t-col d "Ratio")))
    ;; entities, a missing cell, and UTF-8
    (is-equal '("alpha & beta" nil "x" "<tag>" "ünï") (%xl-t-col d "Note")))
  ;; table 2: rows 10-13, the columns are found from the data
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :start-row 10)))
    (is-equal '("Gene" "Expr") (df-names d))
    (is-equal '("g1" "g2" "g3") (%xl-t-col d "Gene"))
    (is-equal '(1 2 3) (%xl-t-col d "Expr")))
  (is-equal '(1 2 3) (%xl-t-col (read-xlsx (%xl-t-path "tiny.xlsx") :start-row 10 :end-row 13) "Expr"))
  ;; a one-row range is just a header; a range may stop short
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :start-row 10 :end-row 10)))
    (is-equal 0 (df-nrow d)) (is-equal '("Gene" "Expr") (df-names d)))
  (is-equal 2 (df-nrow (read-xlsx (%xl-t-path "tiny.xlsx") :start-row 10 :end-row 12))))

(deftest xlsx-column-ranges
  ;; table 3 sits in columns F-G, rows 1-3: letters or numbers
  (dolist (kw (list (list :start-column "F") (list :start-column 6) (list :start-column "f" :end-column "G")))
    (let ((d (apply #'read-xlsx (%xl-t-path "tiny.xlsx") :end-row 3 kw)))
      (is-equal '("Key" "Val") (df-names d))
      (is-equal '("k1" "k2") (%xl-t-col d "Key"))
      (is-equal '(100 200) (%xl-t-col d "Val"))))
  (is-equal '("Count" "Ratio") (df-names (read-xlsx (%xl-t-path "tiny.xlsx") :end-row 6 :start-column "B" :end-column "C")))
  ;; a wider range than the data keeps the empty columns, named V<n>
  (is-equal '("Gene" "Expr" "V3") (df-names (read-xlsx (%xl-t-path "tiny.xlsx") :start-row 10 :end-column "C"))))

(deftest xlsx-sheet-selection
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :sheet 2 :start-row 3)))
    (is-equal '("a" "b" "c") (df-names d))
    (is-equal '(1 2 3 4) (%xl-t-col d "a"))
    (is-equal '(1 4 9 16) (%xl-t-col d "b"))
    (is (%xl-t-near '(0.5 1.0 1.5 2.0) (%xl-t-col d "c"))))
  (is-equal '("a" "b" "c") (df-names (read-xlsx (%xl-t-path "tiny.xlsx") :sheet "Counts" :start-row 3)))
  (is-equal '("a" "b" "c") (df-names (read-xlsx (%xl-t-path "tiny.xlsx") :sheet "counts" :start-row 3)))
  ;; without START-ROW the title in A1 is taken for the header (which is why START-ROW exists)
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :sheet 2)))
    (is-equal "A title that is not part of the table" (car (df-names d)))
    (is-equal '("V2" "V3" "V4") (cdr (df-names d)))
    (is-equal 5 (df-nrow d)))
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :sheet 2 :start-row 4 :header nil)))
    (is-equal '("V1" "V2" "V3") (df-names d))
    (is-equal 4 (df-nrow d))))

(deftest xlsx-big-sheet-dynamic-huffman
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :sheet 3)))
    (is-equal '("n" "sq" "name" "half") (df-names d))
    (is-equal 400 (df-nrow d))
    (is-equal (loop for n from 1 to 400 collect n) (%xl-t-col d "n"))
    (is-equal (loop for n from 1 to 400 collect (* n n)) (%xl-t-col d "sq"))
    (is-equal (loop for n from 1 to 400 collect (format nil "item~D" (mod n 17))) (%xl-t-col d "name"))
    (is (%xl-t-near (loop for n from 1 to 400 collect (* n 0.5)) (%xl-t-col d "half")))
    (is-equal 400 (df-nrow (read-xlsx (%xl-t-path "tiny.xlsx") :sheet "Big" :start-row 1 :end-row 401)))
    (is-equal 101 (df-nrow (read-xlsx (%xl-t-path "tiny.xlsx") :sheet "Big" :start-row 101 :end-row 201 :header nil)))
    (is-equal 100 (df-nrow (read-xlsx (%xl-t-path "tiny.xlsx") :sheet "Big" :start-row 101 :end-row 201)))))

(deftest xlsx-cell-types
  ;; shared strings (with rich text runs and phonetic runs), inline strings, booleans, errors, formulas, cells without references
  (let ((d (read-xlsx (%xl-t-path "handmade.xlsx"))))
    (is-equal '("V1" "V2" "name" "inline" "Rich text") (df-names d))
    (is-equal 4 (df-nrow d))
    (is-equal '(nil nil nil 7) (%xl-t-col d "V1"))
    (is-equal '(nil nil nil 8) (%xl-t-col d "V2"))
    (is (%xl-t-near '(1.0 2.5 0.001 nil) (%xl-t-col d "name")))
    (is-equal '("TRUE" "FALSE" "formula text" nil) (%xl-t-col d "inline"))
    (is-equal (list (concatenate 'string "a&b c" (string (code-char 13))) nil nil nil) (%xl-t-col d "Rich text")))
  (let ((d (read-xlsx (%xl-t-path "handmade.xlsx") :start-column "C" :start-row 3 :header nil)))
    (is-equal '("V1" "V2" "V3") (df-names d))
    (is-equal 3 (df-nrow d))))

(deftest xlsx-second-sheet-by-name
  ;; reached through an absolute relationship target; the name has a space and is matched ignoring case
  (let ((d (read-xlsx (%xl-t-path "handmade.xlsx") :sheet "second ONE" :header nil)))
    (is-equal '("V1" "V2") (df-names d))
    (is-equal '(10 30) (%xl-t-col d "V1"))
    (is-equal '(20 40) (%xl-t-col d "V2")))
  (let ((d (read-xlsx (%xl-t-path "handmade.xlsx") :sheet 2)))
    (is-equal '("10" "20") (df-names d))
    (is-equal '(30) (%xl-t-col d "10"))))

(deftest xlsx-the-frame-works-with-the-rest
  (let ((d (read-xlsx (%xl-t-path "tiny.xlsx") :end-row 6 :end-column 4)))
    (is-equal 3 (df-nrow (df-filter d (lambda (row) (let ((c (funcall row "Count"))) (and c (>= c 20)))))))
    (is-equal 5 (length (df-levels d "Sample")))))

(deftest xlsx-scanning-a-large-sheet-is-linear
  ;; POSITION turns a whole string into a list, so a scanner built on it took minutes on a 1 MB sheet (a real 204 x 146 workbook);
  ;; 12,000 cells (about 400 KB of XML) must scan at once
  (let* ((rows (loop for r from 1 to 600 collect (format nil "<row r=\"~D\">~{~A~}</row>" r
                                                          (loop for c from 1 to 20 collect (format nil "<c r=\"~A~D\"><v>~D</v></c>" (string (code-char (+ 64 c))) r (* r c))))))
         (xml (%string-concat "<worksheet><sheetData>" (%join-strings rows "") "</sheetData></worksheet>"))
         (got (%xl-sheet-rows xml (vector) 100 200 1 nil)))
    (is (> (length xml) 300000))
    (is-equal 101 (length got))
    (is-equal 100 (car (car got)))
    (is-equal 2000 (cdr (car (last (cdr (car got))))))
    (let ((n 0)) (%xl-scan xml (lambda (ev x a) (setq n (+ n 1)) nil)) (is-equal (+ 4 (* 600 2) (* 12000 5)) n))))

(deftest xlsx-errors
  (is (search "no sheet number 4" (%xl-t-error (%xl-t-path "tiny.xlsx") :sheet 4)))
  (is (search "no sheet number 0" (%xl-t-error (%xl-t-path "tiny.xlsx") :sheet 0)))
  (is (search "no sheet named Nope" (%xl-t-error (%xl-t-path "tiny.xlsx") :sheet "Nope")))
  (is (search "Samples, Counts, Big" (%xl-t-error (%xl-t-path "tiny.xlsx") :sheet "Nope")))
  (is (search "START-ROW" (%xl-t-error (%xl-t-path "tiny.xlsx") :start-row 0)))
  (is (search "END-ROW" (%xl-t-error (%xl-t-path "tiny.xlsx") :end-row -1)))
  (is (search "before START-ROW" (%xl-t-error (%xl-t-path "tiny.xlsx") :start-row 5 :end-row 4)))
  (is (search "START-COLUMN" (%xl-t-error (%xl-t-path "tiny.xlsx") :start-column "1A")))
  (is (search "no data" (%xl-t-error (%xl-t-path "tiny.xlsx") :start-row 50)))
  (is (search "no data" (%xl-t-error (%xl-t-path "tiny.xlsx") :start-row 7 :end-row 9)))
  (signals-error (read-xlsx (%xl-t-path "no-such-file.xlsx"))))
