;;;; gameboy-designer-tests.lisp -- the Tile Designer of the Game Boy Tool Kit, driven by keys and the mouse.

(in-package :cl)

(defun %td-setup (&key (rows 30) (cols 100) name (size '(8 8)))
  (let* ((wm (make-wm rows cols)) (w (open-tile-designer wm :name name :size size)))
    (wm-draw wm)
    (values wm w)))

(defun %td-keys (wm &rest keys)
  (wm-run-events wm (mapcar (lambda (k) (let ((key (parse-key k))) (list :key (key-code key) (key-mods key)))) keys)))

(defun %td-type (wm text) (wm-run-events wm (map 'list (lambda (c) (list :key (char-code c) 0)) text)))

(defun %td-at (w x y)
  "The screen cell of the picture's pixel X, Y."
  (destructuring-bind (x0 y0 cols rows) (td-origin w)
    (declare (ignore cols rows))
    (list (+ (window-x w) 1 x0 (* 2 (- x (td-view-x w)))) (+ (window-y w) 1 y0 (- y (td-view-y w))))))

(defun %td-mouse (wm w button &rest points)
  "Press BUTTON at the first of POINTS, drag through the others and release at the last."
  (let ((cells (mapcar (lambda (p) (%td-at w (car p) (cadr p))) points)))
    (wm-run-events wm (append (list (list :mouse :press (car (car cells)) (cadr (car cells)) button 0))
                              (mapcar (lambda (c) (list :mouse :drag (car c) (cadr c) button 0)) (cdr cells))
                              (let ((c (car (last cells)))) (list (list :mouse :release (car c) (cadr c) button 0)))))))

(defun %td-click (wm w label)
  "Click the button LABEL (a prefix of it)."
  (let ((b (find-if (lambda (b) (eql 0 (search label (nth 4 b)))) (game-buttons w))))
    (unless b (error "No button ~A" label))
    (wm-run-events wm (list (list :mouse :press (+ (window-x w) 1 (cadr b)) (+ (window-y w) 1 (car b)) 0 0)))))

(defun %td-count (w shade) (count shade (td-pixels w)))

(deftest tile-designer-draws-with-keys
  (multiple-value-bind (wm w) (%td-setup)
    (is-equal 0 (%td-count w 3))
    (%td-keys wm "SPC" "<right>" "2" "SPC" "<down>" "1" "RET")
    (is-equal '("#+......" ".-......") (subseq (tile-design-rows w) 0 2))
    (is (td-modified-p w))
    (%td-keys wm "u") (is-equal 0 (%td-count w 1))
    (%td-keys wm "r") (is-equal 1 (%td-count w 1))
    (%td-keys wm "x") (is-equal 0 (%td-count w 1))
    (%td-keys wm "u" "u" "u" "u" "u") (is-equal 64 (%td-count w 0))
    ;; pen down: the arrow keys draw
    (%td-keys wm "3" "d" "<right>" "<right>" "<down>" "d" "<down>")
    (is-equal 4 (%td-count w 3))
    ;; the cursor stops at the edges
    (dotimes (i 12) (%td-keys wm "<right>" "<down>"))
    (is-equal '(7 7) (list (td-cx w) (td-cy w)))))

(deftest tile-designer-space-clears-a-drawn-pixel
  (multiple-value-bind (wm w) (%td-setup)
    (%td-keys wm "SPC") (is-equal 3 (td-pixel w 0 0))
    (%td-keys wm "SPC") (is-equal 0 (td-pixel w 0 0))
    (%td-keys wm "u") (is-equal 3 (td-pixel w 0 0))
    (%td-keys wm "1" "SPC") (is-equal 0 (td-pixel w 0 0))       ; whatever its shade
    (%td-keys wm "SPC") (is-equal 1 (td-pixel w 0 0))
    (%td-keys wm "c" "m" "SPC") (is-equal 2 (%td-count w 1))    ; and its mirror image
    (%td-keys wm "SPC") (is-equal 64 (%td-count w 0))
    ;; the mouse still draws over a drawn pixel, and so does a fill
    (%td-keys wm "m" "m" "m" "3") (%td-mouse wm w 0 '(2 2)) (%td-mouse wm w 0 '(2 2)) (is-equal 3 (td-pixel w 2 2))
    (%td-keys wm "f" "2" "SPC") (is-equal 2 (td-pixel w 2 2))))

(deftest tile-designer-draws-with-the-mouse
  (multiple-value-bind (wm w) (%td-setup)
    ;; a fast drag leaves no gaps, and is one step of undo
    (%td-mouse wm w 0 '(0 0) '(7 7))
    (is (loop for i below 8 always (= 3 (td-pixel w i i))))
    (is-equal 8 (%td-count w 3))
    (%td-mouse wm w 2 '(3 3))                          ; the right button erases
    (is-equal 7 (%td-count w 3))
    (%td-keys wm "2") (%td-mouse wm w 1 '(5 5))        ; the middle one takes the shade
    (is-equal 3 (td-shade w))
    (%td-keys wm "u" "u")
    (is-equal 64 (%td-count w 0))
    ;; a box, then fill inside it
    (%td-click wm w "Box") (%td-mouse wm w 0 '(1 1) '(3 4) '(6 6))
    (is-equal 20 (%td-count w 3))
    (%td-click wm w "Fill") (%td-click wm w "draw with shade 1") (%td-mouse wm w 0 '(3 3))
    (is-equal 16 (%td-count w 1))
    (is-equal 28 (%td-count w 0))
    ;; a line from the keyboard: Space at both ends, Escape gives up
    (%td-keys wm "c" "l" "3" "SPC" "<right>" "<right>" "ESC") (is-equal 0 (%td-count w 3))
    (%td-keys wm "SPC" "<right>" "<right>" "SPC") (is-equal 3 (%td-count w 3))
    ;; the line also gets drawn when the mouse lets go outside the picture
    (%td-keys wm "c")
    (let ((a (%td-at w 0 0)))
      (wm-run-events wm (list (list :mouse :press (car a) (cadr a) 0 0) (list :mouse :release (+ (car a) 40) (cadr a) 0 0))))
    (is-equal 8 (%td-count w 3))))

(deftest tile-designer-mirrors-and-moves
  (multiple-value-bind (wm w) (%td-setup)
    (%td-keys wm "m" "SPC") (is-equal "#......#" (car (tile-design-rows w)))
    (%td-keys wm "c" "m" "m" "SPC") (is-equal 4 (%td-count w 3))
    (%td-keys wm "c" "m" "SPC" "<right>" "2" "SPC")
    (is-equal "#+......" (car (tile-design-rows w)))
    (%td-keys wm "h") (is-equal "......+#" (car (tile-design-rows w)))
    (%td-keys wm "v") (is-equal "......+#" (car (last (tile-design-rows w))))
    (%td-keys wm "S-<right>") (is-equal "#......+" (car (last (tile-design-rows w))))
    (%td-keys wm "S-<down>") (is-equal "#......+" (car (tile-design-rows w)))
    (let ((before (tile-design-text w)))
      (%td-keys wm "t" "t" "t" "t") (is-equal before (tile-design-text w)))))

(deftest tile-designer-sizes
  (is-equal '(16 24) (multiple-value-list (td-parse-size "16x24")))
  (is-equal '(8 16) (multiple-value-list (td-parse-size " 8 by 16 ")))
  (is (null (td-parse-size "16")))
  (multiple-value-bind (wm w) (%td-setup :size '(8 16))
    (is-equal '(8 16) (list (td-width w) (td-height w)))
    (is (not (td-modified-p w)))
    (is (screen-find-text (wm-screen wm) "8x16: 2 tiles"))
    (%td-keys wm "SPC")
    ;; the menu: 8x8 8x16 16x8 16x16 ...
    (%td-keys wm "s" "<down>" "<down>" "<down>" "RET")
    (is-equal '(16 16 256) (list (td-width w) (td-height w) (length (td-pixels w))))
    (is-equal 3 (td-pixel w 0 0))
    ;; any other size
    (%td-keys wm "s" "<up>" "RET") (dotimes (i 5) (%td-keys wm "DEL")) (%td-type wm "24x40") (%td-keys wm "RET")
    (is-equal '(24 40) (list (td-width w) (td-height w)))
    (%td-keys wm "u" "u") (is-equal '(8 16) (list (td-width w) (td-height w)))
    ;; sizes that cannot be
    (td-resize w 12 8) (is (search "multiples of 8" (wm-message wm)))
    (td-resize w 160 144) (is (search "128 tiles" (wm-message wm)))
    (is-equal '(8 16) (list (td-width w) (td-height w)))
    ;; turning a tall picture makes a wide one
    (%td-keys wm "t") (is-equal '(16 8) (list (td-width w) (td-height w))) (is-equal 3 (td-pixel w 15 0)))
  ;; a picture larger than the window scrolls with the cursor and the mouse still finds its pixels
  (multiple-value-bind (wm w) (%td-setup :rows 24 :cols 80 :size '(64 64))
    (dotimes (i 63) (%td-keys wm "<right>" "<down>"))
    (is (> (td-view-x w) 0)) (is (> (td-view-y w) 0))
    (%td-mouse wm w 0 '(62 61)) (is-equal 3 (td-pixel w 62 61))
    (is-equal 1 (%td-count w 3))))

(defparameter *td-source* "(in-package :gb-user)

(defgame demo)

(deftiles ship                          ; the hero
  \"...##...\"
  \"..####..\"                            ; a cockpit
  \"########\"
  \"########\"
  \"##.##.##\"
  \"#..##..#\"
  \"...##...\"
  \"..#..#..\")

(defroutine main () (put-sprite 0 1 2 ship))
")

(defun %td-editor (wm text)
  (let ((ed (open-editor wm)) (b (make-buffer "demo.lisp" text)))
    (setf (buffer-mode b) 'lisp-mode (ed-buffers ed) (list b))
    (ed-switch-to-buffer ed b)
    (setf (buffer-modified b) nil)
    (values ed b)))

(deftest tile-designer-and-the-editor
  (let ((wm (make-wm 30 110)))
    (multiple-value-bind (ed b) (%td-editor wm *td-source*)
      (wm-draw wm)
      ;; outside a DEFTILES form the command only says so
      (buf-goto b 2 1) (%td-keys wm "C-c" "C-t") (is (search "not in a DEFTILES" (ed-message ed)))
      (buf-goto b 6 4) (%td-keys wm "C-c" "C-t")
      (let ((w (wm-focus wm)))
        (is (typep w 'tile-designer))
        (is-equal "ship" (td-name w))
        (is-equal "########" (nth 2 (tile-design-rows w)))
        (is (not (td-modified-p w)))
        ;; one pixel changed and written back: nothing else in the text changes, not even the comments
        (%td-keys wm "2" "SPC" "w")
        (is-equal 0 (mismatch-count (buffer-string b) *td-source* 1))
        (is (search "\"+..##...\"" (buffer-string b)))
        (is (search "; a cockpit" (buffer-string b)))
        (is (not (td-modified-p w)))
        (is (buffer-modified b))
        (buf-undo b) (is-equal *td-source* (buffer-string b)) (buf-redo b)
        ;; another size rewrites the form in its place
        (td-resize w 16 16) (%td-keys wm "w")
        (is-equal 1 (length (%td-forms (buffer-string b))))
        (is-equal 16 (length (nth 3 (car (%td-forms (buffer-string b))))))
        (is (search "(defroutine main () (put-sprite" (buffer-string b)))
        ;; under a new name it is added after the others
        (%td-keys wm "n") (dotimes (i 4) (%td-keys wm "DEL")) (%td-type wm "Enemy") (%td-keys wm "RET" "w")
        (is-equal '("SHIP" "ENEMY") (mapcar #'car (%td-forms (buffer-string b))))
        (is (< (search "(deftiles enemy" (buffer-string b)) (search "(defroutine" (buffer-string b))))
        ;; and can be opened from the menu again
        (%td-keys wm "o" "RET") (is-equal "ship" (td-name w)))))
  ;; into a file with no tiles yet: after DEFGAME; into an empty buffer: at the start
  (let ((wm (make-wm 30 110)))
    (multiple-value-bind (ed b) (%td-editor wm (format nil "(in-package :gb-user)~%(defgame x)~%(defram y u8)~%"))
      (declare (ignore ed))
      (let ((w (open-tile-designer wm)))
        (td-put-in-buffer w b)
        (is (< (search "(defgame" (buffer-string b)) (search "(deftiles" (buffer-string b)) (search "(defram" (buffer-string b))))
        (let ((e (make-buffer "empty"))) (td-put-in-buffer w e) (is-equal (tile-design-text w) (string-trim '(#\Newline) (buffer-string e))))))))

(defun mismatch-count (a b allowed)
  "How many more characters than ALLOWED differ between the equally long texts A and B."
  (if (= (length a) (length b)) (- (count nil (map 'list #'char= a b)) allowed) :length))

(deftest tile-designer-and-the-game
  (let ((gameboy::*game* nil) (rows '("...##..." "..####.." "########" "########" "##.##.##" "#..##..#" "...##..." "..-..+..")))
    (multiple-value-bind (wm w) (%td-setup)
      (%td-keys wm "a") (is (search "DEFGAME" (wm-message wm))))         ; no game yet
    (eval '(gameboy:defgame demo))
    (gameboy::%define-tiles 'ship rows)
    (gameboy::%define-tiles 'wide '("................" "................" "................" "................"
                                    "................" "................" "................" "###############-"))
    (is-equal rows (gameboy::%tile-rows 'ship))
    (is-equal "###############-" (car (last (gameboy::%tile-rows 'wide))))
    ;; the designer opens tiles of the game by name, however they were made, and puts them back under the same number
    (multiple-value-bind (wm w) (%td-setup :name "wide")
      (is-equal '(16 8) (list (td-width w) (td-height w)))
      (let ((first (gameboy:game-constant 'wide)))
        (dotimes (i 200) (gameboy::%define-tiles 'wide (tile-design-rows w)))     ; as often as one likes
        (%td-keys wm "SPC" "a")
        (is-equal first (gameboy:game-constant 'wide))
        (is-equal 3 (length (gameboy::%game-tiles gameboy::*game*)))
        (is-equal "#..............." (car (gameboy::%tile-rows 'wide)))
        (is-equal rows (gameboy::%tile-rows 'ship)))
      (is (td-modified-p w))                                              ; it is not in any source yet
      (td-resize w 16 16) (%td-keys wm "a")                               ; more tiles need new numbers
      (is-equal 131 (gameboy:game-constant 'wide)))))

(deftest tile-designer-keeps-the-set
  (let* ((rows (loop repeat 8 collect "........")) (source (format nil "(deftiles rock (:set cave)~{~%  ~S~})~%" rows)) (b (make-buffer "s" source)) (form (car (%td-forms source))))
    (multiple-value-bind (wm w) (%td-setup)
      (declare (ignore wm))
      (td-load w (car form) (nth 3 form) b (nth 4 form))
      (is-equal (string-trim '(#\Newline) source) (tile-design-text w))
      (td-set w 0 0 3) (td-put-in-buffer w b)
      (is (search "(deftiles rock (:set cave)" (buffer-string b))) (is (search "\"#.......\"" (buffer-string b)))
      (td-resize w 8 16) (td-put-in-buffer w b)
      (is-equal 1 (length (%td-forms (buffer-string b))))
      (is (search "(deftiles rock (:set cave)" (buffer-string b)))
      (let ((gameboy::*game* nil))
        (gameboy::%start-game "T" t)
        (td-define w)
        (is-equal 254 (gameboy:game-constant 'rock))))))

(deftest tile-designer-closing
  (multiple-value-bind (wm w) (%td-setup)
    (%td-keys wm "q") (is (not (member w (wm-windows wm)))))           ; nothing to lose
  (multiple-value-bind (wm w) (%td-setup)
    (%td-keys wm "SPC" "q") (is (member w (wm-windows wm))) (is (search "Close again" (wm-message wm)))
    (is (search "changed tiles" (window-quit-warning w)))
    (%td-keys wm "<right>" "SPC" "q") (is (member w (wm-windows wm)))  ; a change since: asks again
    (%td-keys wm "q") (is (not (member w (wm-windows wm)))))
  (multiple-value-bind (wm w) (%td-setup)
    (%td-keys wm "SPC" "y") (is (not (td-modified-p w))) (is (search "(deftiles tiles" (current-kill 0)))
    (%td-keys wm "SPC" "w"))
  (let ((wm (make-wm 30 100)))
    (wm-select-activity wm #\A) (is (typep (wm-focus wm) 'tile-designer))))

(deftest tile-designer-keeps-the-palette
  (let* ((rows (loop repeat 8 collect "...#....")) (gameboy::*game* nil)
         (source (format nil "(deftiles rose (:palette petals) (:set cave)~{~%  ~S~})~%" rows)) (b (make-buffer "s" source)) (form (car (%td-forms source))))
    (is-equal "PETALS" (string (nth 5 form)))
    (multiple-value-bind (wm w) (%td-setup)
      (declare (ignorable wm))
      (td-load w (car form) (nth 3 form) b (nth 4 form) (nth 5 form))
      (is (search "(deftiles rose (:set cave) (:palette petals)" (tile-design-text w)))
      (is (eq *td-shades* (%td-colors w)))                   ; no game has that palette yet
      (eval '(progn (gameboy:defgame test :color t) (gameboy:defpalette petals gameboy::white gameboy::pink gameboy::red "#102030")))
      (is-equal (rgb 16 32 48) (svref (%td-colors w) 3))
      (td-define w)
      (is-equal 1 (car (gameboy::%tileset-colors (gameboy::%tileset :cave))))
      (td-load w "other" rows)
      (is-equal nil (td-palette w))
      (td-open w "rose")
      (is-equal "petals" (td-palette w)))))
