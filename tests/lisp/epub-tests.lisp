;;;; epub-tests.lisp -- the EPUB reader: container, contents, chapter text, picture decoders and the reader window.  The fixtures are
;;;; tests/data/sample.epub (EPUB 3 navigation document, six kinds of picture) and tests/data/sample-ncx.epub (EPUB 2 NCX, sub-folders,
;;;; a percent-encoded picture name); tests/data/make-test-epubs.py regenerates both.

(in-package :cl)

(defun %ept-path (name) (%string-concat "tests/data/" name))
(defun %ept-book () (epub-open (%ept-path "sample.epub")))
(defun %ept-text (page) (join-lines (epage-lines page)))
(defun %ept-has (text needle) (and (search needle text) t))
(defun %ept-px (img x y)
  (let ((p (image-pixels img)) (o (* 3 (+ (* y (image-width img)) x))))
    (list (char-code (char p o)) (char-code (char p (+ o 1))) (char-code (char p (+ o 2))))))
(defun %ept-near (a b &optional (tol 12)) (every (lambda (x y) (<= (abs (- x y)) tol)) a b))

(deftest epub-metadata-and-contents
  (let ((b (%ept-book)))
    (is-equal "Sample Book" (epub-title b))
    (is-equal "A. Writer" (epub-author b))
    (is-equal '("OEBPS/ch1.xhtml" "OEBPS/ch2.xhtml" "OEBPS/ch3.xhtml") (epub-spine b))
    (is-equal '((0 "Chapter One" 0 nil) (1 "A second heading" 0 "sec2") (0 "Pictures" 1 "pics") (0 "Last words" 2 nil)) (epub-toc b))
    (is-equal "Pictures" (epub-chapter-title b 1))))

(deftest epub-ncx-contents-and-relative-paths
  (let ((b (epub-open (%ept-path "sample-ncx.epub"))))
    (is-equal "NCX Book" (epub-title b))
    (is-equal '("OEBPS/text/c1.xhtml" "OEBPS/text/c2.xhtml") (epub-spine b))
    (is-equal '((0 "Alpha" 0 nil) (1 "Middle" 0 "mid") (0 "Beta" 1 nil)) (epub-toc b))
    ;; ../images/my%20pic.png from OEBPS/text/ is the part "OEBPS/images/my pic.png"
    (let ((p (epub-render-chapter b 0 60 20)))
      (is-equal "OEBPS/images/my pic.png" (fourth (car (epage-placements p))))
      (is (epub-load-image b "OEBPS/images/my pic.png" 10)))))

(deftest epub-chapter-text
  (let* ((b (%ept-book)) (p (epub-render-chapter b 0 60 20)) (text (%ept-text p)))
    (is (%ept-has text "CHAPTER ONE"))
    (is (%ept-has text "==========="))
    (is (%ept-has text "past the café with the green door"))                  ; named and numeric entities, UTF-8
    (is (%ept-has text "grass — past"))
    (is (%ept-has text "A second heading"))
    (is (%ept-has text "  • apples")) (is (%ept-has text "    • conference")) (is (%ept-has text " 2. second"))
    (is (%ept-has text "  To be, or not to be"))                               ; block quote
    (is (%ept-has text "    indented"))                                        ; <pre> keeps its layout
    (is (%ept-has text "Name | Qty"))
    (is (not (%ept-has text "color: red")))                                    ; <style> and <head> are skipped
    (is (every (lambda (l) (<= (utf8-length l) 60)) (epage-lines p)))
    (is-equal 11 (cdr (assoc "sec2" (epage-anchors p) :test #'string=)))
    (is (assoc "end1" (epage-anchors p) :test #'string=))
    ;; narrower window, narrower lines
    (is (every (lambda (l) (<= (utf8-length l) 30)) (epage-lines (epub-render-chapter b 0 30 20))))))

(deftest epub-pictures-in-the-text
  (let* ((b (%ept-book)) (p (epub-render-chapter b 1 60 20)) (text (%ept-text p)))
    (is-equal 7 (length (epage-placements p)))                                  ; the missing picture has no placement
    (is (not (%ept-has text "[image: Four quadrants]")))                       ; the picture covers its rows: no label text
    (is (%ept-has text "[image: Not there]"))                                   ; one that is missing keeps its label
    (let ((pl (car (epage-placements p))))
      (is (> (second pl) 0)) (is (> (third pl) 0))
      (is-equal "[image: Four quadrants]" (fifth pl))
      (is-equal " " (nth (first pl) (epage-lines p))) (is-equal " " (nth (+ (first pl) 1) (epage-lines p))))
    ;; no picture is taller than asked for
    (is (every (lambda (pl) (<= (second pl) 20)) (epage-placements p)))
    (is (every (lambda (pl) (<= (second pl) 8)) (epage-placements (epub-render-chapter b 1 60 8))))))

(deftest epub-decoders
  (let ((b (%ept-book)) (red '(220 30 30)) (green '(30 200 30)) (blue '(30 30 220)) (yellow '(230 230 40)))
    (dolist (name '("quad.png" "quad.jpg" "pal.png"))
      (let ((img (epub-load-image b (%string-concat "OEBPS/images/" name) 20)))
        (is (and img (= 64 (image-width img)) (= 48 (image-height img))))
        (when img
          (is (%ept-near red (%ept-px img 4 4))) (is (%ept-near green (%ept-px img 60 4)))
          (is (%ept-near blue (%ept-px img 4 44))) (is (%ept-near yellow (%ept-px img 60 44))))))
    (let ((g (epub-load-image b "OEBPS/images/gray.jpg" 20)))                  ; one component
      (is (and g (%ept-near '(200 200 200) (%ept-px g 3 3)) (%ept-near '(90 90 90) (%ept-px g 36 3)))))
    (let ((a (epub-load-image b "OEBPS/images/rgba.png" 20)))                 ; transparency becomes white
      (is (and a (equal '(255 255 255) (%ept-px a 1 1)) (equal '(200 0 200) (%ept-px a 16 16)))))
    (let ((g (epub-load-image b "OEBPS/images/quad.gif" 20)))
      (is (and g (= 64 (image-width g)) (not (equal (%ept-px g 4 4) (%ept-px g 60 44)))))))
  ;; a JPEG is reconstructed at 1/8, 1/4, 1/2 or full size from the same coefficients
  (let* ((b (%ept-book)) (bytes (epub-part-bytes b "OEBPS/images/gradient.jpg")))
    (dolist (n '(1 2 4 8))
      (let ((img (%ep-jpeg-decode bytes n)))
        (is-equal (* 80 n) (image-width img)) (is-equal (* 60 n) (image-height img))
        (is (%ept-near '(0 0 128) (%ept-px img 0 0) 16))
        (is (%ept-near '(128 128 128) (%ept-px img (floor (image-width img) 2) (floor (image-height img) 2)) 16))
        (is (%ept-near '(255 255 128) (%ept-px img (- (image-width img) 1) (- (image-height img) 1)) 16)))))
  ;; not decodable: reported, not signalled
  (let ((b (%ept-book)))
    (is (null (epub-load-image b "OEBPS/images/missing.png" 20)))
    (is (null (epub-image-info b "OEBPS/ch1.xhtml")))))

(deftest epub-text-is-decoded-as-utf8
  (let* ((b (%ept-book)) (p (epub-render-chapter b 2 70 20)) (text (%ept-text p))
         (apos (utf8-from-codes '(#x2019))) (ldq (utf8-from-codes '(#x201C))))
    (is (%ept-has text (%string-concat "It" apos "s na" (utf8-from-codes '(#xEF)) "ve")))        ; raw UTF-8 in the file
    (is (%ept-has text (utf8-from-codes '(#x4E2D #x6587))))
    (is (%ept-has text (%string-concat "today" apos "s " ldq "quote")))                            ; the book that was encoded twice
    (is (%ept-has text (%string-concat "caf" (utf8-from-codes '(#xE9)) " au lait")))
    (is (not (%ept-has text (utf8-from-codes '(226)))))
    (is (not (%ept-has text (utf8-from-codes '(160)))))))

(deftest epub-repairs-text-encoded-twice
  (let ((apos (utf8-from-codes '(#x2019))) (e-acute (utf8-from-codes '(233))))
    ;; U+2019 as the bytes E2 80 99, each re-encoded as a character (Latin-1 reading), or read as Windows-1252 (a-circ, euro, trademark)
    (is-equal (%string-concat "today" apos "s") (%ep-fix-text (%string-concat "today" (utf8-from-codes '(226 128 153)) "s")))
    (is-equal (%string-concat "today" apos "s") (%ep-fix-text (%string-concat "today" (utf8-from-codes '(226 #x20AC #x2122)) "s")))
    (is-equal (%string-concat "caf" e-acute " au lait") (%ep-fix-text (%string-concat "caf" (utf8-from-codes '(195 169)) " au lait")))
    (is-equal "a b" (%ep-fix-text (%string-concat "a" (utf8-from-codes '(194 160)) "b")))        ; mojibake no-break space
    (is-equal "a b" (%ep-fix-text (%string-concat "a" (utf8-from-codes '(160)) "b")))            ; the real thing
    ;; good text is left alone
    (let ((good (%string-concat "caf" e-acute " it" apos "s " (utf8-from-codes '(#x4E2D #x6587)))))
      (is-equal good (%ep-fix-text good)))
    ;; a lone accented capital that is not part of a sequence survives
    (let ((s (%string-concat "x" (utf8-from-codes '(226)) " y" (utf8-from-codes '(194 160)))))
      (is-equal (%string-concat "x" (utf8-from-codes '(226)) " y ") (%ep-fix-text s)))))

(deftest epub-scale-chooses-enough-pixels
  (is-equal 1 (%ep-jpeg-scale 1600 100)) (is-equal 8 (%ep-jpeg-scale 1600 1600)) (is-equal 8 (%ep-jpeg-scale 100 800))
  (is-equal 4 (%ep-jpeg-scale 1600 800)) (is-equal 2 (%ep-jpeg-scale 1600 400)))

;;; ---- the window ---------------------------------------------------------------------------------------------------------------------------

(defun %ept-open (&key (rows 30) (cols 90) (file "sample.epub"))
  (let* ((wm (make-wm rows cols)) (w (open-epub wm (%ept-path file))))
    (wm-draw wm)
    (values wm w)))
(defun %ept-screen (wm) (screen-text (wm-screen wm)))
(defun %ept-seen (wm text) (and (search text (%ept-screen wm)) t))
(defun %ept-key (wm w code &optional (mods 0)) (window-key w (normalize-key code mods)) (wm-draw wm))
(defun %ept-type (wm w string) (dotimes (i (length string)) (%ept-key wm w (char-code (char string i)))))
(defun %ept-line (w) (point-line (ed-buffer w)))

(deftest epub-window-shows-first-chapter
  (multiple-value-bind (wm w) (%ept-open)
    (is (typep w 'epub-window)) (is (typep w 'editor-window))
    (is (%ept-seen wm "CHAPTER ONE")) (is (%ept-seen wm "EPUB: Sample Book"))
    (is (%ept-seen wm "Sample Book -- 1/3 Chapter One"))                       ; the mode line
    (is (buffer-read-only (ed-buffer w)))
    (is-equal 'epub-mode (buffer-mode (ed-buffer w)))))

(deftest epub-window-chapter-keys
  (multiple-value-bind (wm w) (%ept-open)
    (%ept-key wm w :right)
    (is-equal 1 (epw-chapter w)) (is (%ept-seen wm "Pictures")) (is (%ept-seen wm "2/3 Pictures"))
    (%ept-key wm w :right) (is-equal 2 (epw-chapter w)) (is (%ept-seen wm "LAST WORDS"))
    (%ept-key wm w :right)                                                    ; no further
    (is-equal 2 (epw-chapter w)) (is (%ept-seen wm "last chapter"))
    (%ept-key wm w :left) (%ept-key wm w :left) (is-equal 0 (epw-chapter w))
    (%ept-key wm w :left) (is-equal 0 (epw-chapter w)) (is (%ept-seen wm "first chapter"))))

(deftest epub-window-contents
  (multiple-value-bind (wm w) (%ept-open)
    (%ept-key wm w (char-code #\t))
    (is-equal :toc (epw-showing w))
    (is (%ept-seen wm "Sample Book")) (is (%ept-seen wm "by A. Writer"))
    (is (< (search "Sample Book" (%ept-screen wm)) (search "by A. Writer" (%ept-screen wm)) (search "> Chapter One" (%ept-screen wm))))
    (is (%ept-seen wm "> Chapter One")) (is (%ept-seen wm "  A second heading")) (is (%ept-seen wm "Last words"))
    ;; the point starts on the entry of the current chapter; move down to "Pictures" (the third entry) and choose it
    (%ept-key wm w :down) (%ept-key wm w :down)
    (%ept-key wm w :return)
    (is-equal :text (epw-showing w)) (is-equal 1 (epw-chapter w))
    (is (%ept-seen wm "Pictures"))
    ;; t again, then t leaves without moving
    (%ept-key wm w (char-code #\t)) (is-equal :toc (epw-showing w))
    (is (%ept-seen wm "> Pictures"))                                          ; the current chapter is marked
    (%ept-key wm w (char-code #\t)) (is-equal :text (epw-showing w)) (is-equal 1 (epw-chapter w))
    ;; an entry with a fragment goes to the anchor
    (%ept-key wm w (char-code #\t)) (%ept-key wm w :up) (%ept-key wm w :return)
    (is-equal 0 (epw-chapter w))
    (is-equal (cdr (assoc "sec2" (epage-anchors (epw-page w)) :test #'string=)) (%ept-line w))
    (is (> (%ept-line w) 5))))

(deftest epub-window-uses-editor-keys
  (multiple-value-bind (wm w) (%ept-open :rows 20)
    (is-equal 0 (%ept-line w))
    (%ept-key wm w :down) (%ept-key wm w :down) (is-equal 2 (%ept-line w))      ; arrows move the point, as in any buffer
    (%ept-key wm w :up) (is-equal 1 (%ept-line w))
    (%ept-key wm w :pgdn) (is (> (%ept-line w) 8))                              ; page keys move by a window
    (let ((after-page (%ept-line w)))
      (%ept-key wm w :pgup) (is (< (%ept-line w) after-page)))
    (%ept-key wm w 62 +meta+) (is (= (%ept-line w) (- (buf-nlines (ed-buffer w)) 1)))   ; M-> end of buffer
    (%ept-key wm w 60 +meta+) (is-equal 0 (%ept-line w))                        ; M-<
    ;; incremental search, the editor's own
    (%ept-key wm w 115 +ctrl+) (%ept-type wm w "heading")
    (is (ed-isearch w)) (is (%ept-seen wm "I-search: heading"))
    (%ept-key wm w :return)
    (is (search "heading" (buf-line (ed-buffer w) (%ept-line w))))
    ;; the text cannot be edited
    (%ept-key wm w (char-code #\x))
    (is (not (search "x" (buf-line (ed-buffer w) 0))))))

(deftest epub-window-searches-across-the-chapter-only
  (multiple-value-bind (wm w) (%ept-open)
    (%ept-key wm w :right) (%ept-key wm w :right)
    (%ept-key wm w 115 +ctrl+) (%ept-type wm w "needle") (%ept-key wm w :return)
    (is (search "needle" (buf-line (ed-buffer w) (%ept-line w))))
    (is (>= (point-col (ed-buffer w)) 6))))

(deftest epub-window-draws-pictures
  (multiple-value-bind (wm w) (%ept-open :rows 40 :cols 90)
    (%ept-key wm w :right)
    (let* ((cells (scr-chars (wm-screen wm))))
      ;; no terminal graphics here: half blocks (U+2580) cover the reserved rows
      (is (find 9600 cells))
      (is (some (lambda (pl) (epub-load-image (epw-book w) (fourth pl) (third pl))) (epage-placements (epw-page w)))))
    ;; the first picture's label is hidden under it; a picture that failed to decode keeps its label
    (%ept-key wm w 62 +meta+)                                                 ; M->: the end of the chapter
    (is (%ept-seen wm "[image: Not there]"))))

(deftest epub-window-resize-keeps-place
  (multiple-value-bind (wm w) (%ept-open :rows 30 :cols 100)
    (let ((before (epw-rkey w)))
      (dotimes (i 12) (%ept-key wm w :down))
      (let ((fraction (/ (%ept-line w) (buf-nlines (ed-buffer w)))))
        (setf (window-w w) 50)
        (wm-draw wm)
        (is (not (equal before (epw-rkey w))))
        (is (< (abs (- fraction (/ (%ept-line w) (buf-nlines (ed-buffer w))))) 0.1))
        (is (every (lambda (l) (<= (utf8-length l) 50)) (coerce (buffer-lines (ed-buffer w)) 'list)))))))

(deftest epub-opens-from-the-editor-and-layouts
  (let* ((wm (make-wm 30 90)) (w (open-editor wm :file (%ept-path "sample.epub"))))
    (is (typep w 'epub-window))
    (let ((recipe (window-recipe w)))
      (is-equal :epub (car recipe)) (is-equal 0 (third recipe))
      (is (typep (window-from-recipe wm recipe) 'epub-window))))
  (let* ((wm (make-wm 30 90)) (ed (make-editor-window wm)) (n (length (wm-windows wm))))
    (window-key ed (normalize-key 120 +ctrl+)) (window-key ed (normalize-key 102 +ctrl+))
    (dolist (c (coerce (%ept-path "sample.epub") 'list)) (window-key ed (normalize-key (char-code c) 0)))
    (window-key ed (normalize-key :return 0))
    (is-equal (+ n 1) (length (wm-windows wm)))))

(deftest epub-errors-are-readable
  (is (handler-case (progn (epub-open "tests/data/tiny.xlsx") nil) (error (e) (search "EPUB" (format nil "~A" e)))))
  (is (handler-case (progn (epub-open "tests/data/does-not-exist.epub") nil) (error () t))))
