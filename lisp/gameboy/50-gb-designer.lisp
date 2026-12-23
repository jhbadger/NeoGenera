;;;; 50-gb-designer.lisp -- the Tile Designer: a window for drawing the tiles of a Game Boy game.
;;;;
;;;; A TILE-DESIGNER is a GAME-WINDOW drawn in text: every pixel of the picture is a coloured square two cells wide.  The picture
;;;; can be any multiple of 8 pixels wide and high; one larger than the window scrolls.  Pen, line, box and fill work with the mouse
;;;; and from the keyboard.  A change (a whole stroke) is one step of undo.
;;;;
;;;; What the designer makes is a DEFTILES form.  It goes into the source of the game in the editor, replacing the definition of the
;;;; same name there (and keeping its comments when the size is the same), to the clipboard, or into the game being built.  The
;;;; designer never writes a file: saving is the editor's business.
;;;;
;;;; :Design Tiles, M-x design-tiles or C-c C-t on a DEFTILES form in the editor, F9 A, or (gb:design-tiles 'name) open it.

(in-package :cl)

(defparameter *td-shades* (vector (rgb 224 236 196) (rgb 148 180 108) (rgb 72 108 68) (rgb 18 32 22)) "The colours the four shades are shown in.")

(defun %td-colors (w)
  "The colours the shades of W are shown in: those of its palette, if the game being built has it."
  (let ((p (and (td-palette w) gameboy::*game* (gameboy::%find-palette (intern (string-upcase (td-palette w)) "KEYWORD")))))
    (if p (map 'vector (lambda (c) (apply #'rgb c)) (gameboy::%palette-colors p)) *td-shades*)))

(defun %td-ink (color)
  "Black or white, whichever can be read on COLOR."
  (if (> (+ (* 3 (logand (ash color -16) 255)) (* 6 (logand (ash color -8) 255)) (logand color 255)) 1280) (rgb 20 30 20) (rgb 235 245 215)))
(defparameter *td-marks* ".-+#" "The characters DEFTILES uses for the four shades.")
(defparameter *td-sizes* '((8 8) (8 16) (16 8) (16 16) (24 24) (32 32)) "The sizes offered in the menu.")
(defparameter *td-tools* '((:pen . "Pen") (:line . "Line") (:box . "Box") (:fill . "Fill")))
(defconstant +td-panel+ 26 "Columns of the panel beside the picture.")

(defclass tile-designer (game-window)
  ((name :initform "tiles" :accessor td-name)
   (width :initform 8 :accessor td-width) (height :initform 8 :accessor td-height)
   (pixels :initform (make-array 64 :initial-element 0) :accessor td-pixels)
   (shade :initform 3 :accessor td-shade)
   (tool :initform :pen :accessor td-tool)
   (mirror :initform nil :accessor td-mirror)           ; NIL, :H (left and right alike), :V or :BOTH
   (grid :initform t :accessor td-grid)
   (pen-down :initform nil :accessor td-pen-down)       ; the arrow keys paint as they move
   (cx :initform 0 :accessor td-cx) (cy :initform 0 :accessor td-cy)
   (anchor :initform nil :accessor td-anchor)           ; (x . y) where a line or box begins
   (stroke :initform nil :accessor td-stroke)           ; (shade . last point) while a mouse button is down
   (view-x :initform 0 :accessor td-view-x) (view-y :initform 0 :accessor td-view-y)
   (origin :initform nil :accessor td-origin)           ; (x y columns rows): where the picture is, and the pixels that show
   (undo :initform nil :accessor td-undo) (redo :initform nil :accessor td-redo)
   (saved :initform nil :accessor td-saved)             ; the text of the design when it was last put somewhere
   (closing :initform nil :accessor td-closing)         ; asked once to close with unsaved changes
   (set :initform nil :accessor td-set-name)            ; the set of tiles it belongs to, or NIL
   (palette :initform nil :accessor td-palette)         ; the name of its palette, or NIL
   (buffer :initform nil :accessor td-buffer)           ; the editor buffer the design came from
   (prompt :initform nil :accessor td-prompt)))         ; (label text function) while a line of text is being typed

(defmethod initialize-instance :after ((w tile-designer) &rest args)
  (declare (ignore args))
  (setf (td-saved w) (tile-design-text w)))

(defun td-message (w fmt &rest args)
  (when (window-wm w) (setf (wm-message (window-wm w)) (apply #'format nil fmt args)))
  nil)

;;; ---- the picture ---------------------------------------------------------------------------------------------------------------

(defun td-pixel (w x y) (svref (td-pixels w) (+ (* y (td-width w)) x)))
(defun td-inside-p (w x y) (and (< -1 x (td-width w)) (< -1 y (td-height w))))

(defun %td-state (w) (list (td-name w) (td-width w) (td-height w) (copy-seq (td-pixels w)) (td-buffer w) (td-set-name w) (td-palette w)))

(defun %td-restore (w state)
  (destructuring-bind (name width height pixels buffer set &optional palette) state
    (setf (td-name w) name (td-width w) width (td-height w) height (td-pixels w) (copy-seq pixels) (td-buffer w) buffer (td-set-name w) set (td-palette w) palette
          (td-cx w) (min (td-cx w) (- width 1)) (td-cy w) (min (td-cy w) (- height 1)) (td-anchor w) nil (td-stroke w) nil)))

(defun td-checkpoint (w)
  "Remember the design, for undo, before it is changed."
  (push (%td-state w) (td-undo w))
  (when (> (length (td-undo w)) 200) (setf (td-undo w) (subseq (td-undo w) 0 200)))
  (setf (td-redo w) nil (td-closing w) nil))

(defun td-undo-step (w)
  (if (td-undo w)
      (progn (push (%td-state w) (td-redo w)) (%td-restore w (pop (td-undo w))))
      (td-message w "Nothing to undo")))

(defun td-redo-step (w)
  (if (td-redo w)
      (progn (push (%td-state w) (td-undo w)) (%td-restore w (pop (td-redo w))))
      (td-message w "Nothing to redo")))

(defun %td-images (w x y)
  "The point X, Y and its mirror images."
  (let* ((m (td-mirror w)) (x2 (- (td-width w) 1 x)) (y2 (- (td-height w) 1 y)) (l (list (cons x y))))
    (when (member m '(:h :both)) (pushnew (cons x2 y) l :test #'equal))
    (when (member m '(:v :both)) (pushnew (cons x y2) l :test #'equal))
    (when (eq m :both) (pushnew (cons x2 y2) l :test #'equal))
    l))

(defun td-set (w x y shade)
  "Give the pixel X, Y and its mirror images SHADE.  Points outside the picture are ignored."
  (when (td-inside-p w x y)
    (dolist (p (%td-images w x y)) (setf (svref (td-pixels w) (+ (* (cdr p) (td-width w)) (car p))) shade))))

(defun td-line-points (x0 y0 x1 y1)
  (let* ((dx (abs (- x1 x0))) (dy (- (abs (- y1 y0)))) (sx (if (< x0 x1) 1 -1)) (sy (if (< y0 y1) 1 -1)) (err (+ dx dy)) (l nil))
    (loop
      (push (cons x0 y0) l)
      (when (and (= x0 x1) (= y0 y1)) (return (nreverse l)))
      (let ((e2 (* 2 err)))
        (when (>= e2 dy) (setq err (+ err dy) x0 (+ x0 sx)))
        (when (<= e2 dx) (setq err (+ err dx) y0 (+ y0 sy)))))))

(defun td-box-points (x0 y0 x1 y1)
  (append (td-line-points x0 y0 x1 y0) (td-line-points x0 y1 x1 y1) (td-line-points x0 y0 x0 y1) (td-line-points x1 y0 x1 y1)))

(defun %td-shape (w x y)
  "The points of the line or box from the anchor to X, Y."
  (funcall (if (eq (td-tool w) :box) #'td-box-points #'td-line-points) (car (td-anchor w)) (cdr (td-anchor w)) x y))

(defun td-fill (w x y shade)
  "Give the area of one shade around X, Y the shade SHADE; with a mirror, the areas around its images too."
  (dolist (seed (%td-images w x y))
    (let ((old (td-pixel w (car seed) (cdr seed))) (todo (list seed)))
      (unless (= old shade)
        (loop while todo
              do (destructuring-bind (px . py) (pop todo)
                   (when (and (td-inside-p w px py) (= (td-pixel w px py) old))
                     (setf (svref (td-pixels w) (+ (* py (td-width w)) px)) shade)
                     (setq todo (list* (cons (+ px 1) py) (cons (- px 1) py) (cons px (+ py 1)) (cons px (- py 1)) todo)))))))))

(defun %td-rebuild (w width height pixel)
  "Make the picture WIDTH x HEIGHT, each pixel the value of PIXEL at its place."
  (td-checkpoint w)
  (let ((new (make-array (* width height) :initial-element 0)))
    (dotimes (y height) (dotimes (x width) (setf (svref new (+ (* y width) x)) (funcall pixel x y))))
    (%td-restore w (list (td-name w) width height new (td-buffer w) (td-set-name w)))))

(defun td-flip (w axis)
  (let ((old (copy-seq (td-pixels w))) (wd (td-width w)) (ht (td-height w)))
    (%td-rebuild w wd ht (lambda (x y) (if (eq axis :h) (svref old (+ (* y wd) (- wd 1 x))) (svref old (+ (* (- ht 1 y) wd) x)))))))

(defun td-turn (w)
  "Turn the picture a quarter to the right; one that is not square changes its shape."
  (let ((old (copy-seq (td-pixels w))) (wd (td-width w)) (ht (td-height w)))
    (%td-rebuild w ht wd (lambda (x y) (svref old (+ (* (- ht 1 x) wd) y))))
    (td-fit w)))

(defun td-shift (w dx dy)
  "Move the picture by DX, DY pixels; what leaves at one side comes in at the other."
  (let ((old (copy-seq (td-pixels w))) (wd (td-width w)) (ht (td-height w)))
    (%td-rebuild w wd ht (lambda (x y) (svref old (+ (* (mod (- y dy) ht) wd) (mod (- x dx) wd)))))))

(defun td-clear (w) (%td-rebuild w (td-width w) (td-height w) (constantly 0)))

(defun %td-check-size (width height)
  (cond ((not (and (> width 0) (> height 0) (zerop (mod width 8)) (zerop (mod height 8)))) "Width and height must be multiples of 8")
        ((or (> width 160) (> height 144)) "The Game Boy's screen is 160x144")
        ((> (* width height) (* 64 128)) "That is more than the 128 tiles a game can have")))

(defun td-resize (w width height)
  "Change the size; the picture keeps its top left corner."
  (let ((problem (%td-check-size width height)))
    (if problem
        (td-message w "~A" problem)
        (let ((old (copy-seq (td-pixels w))) (wd (td-width w)) (ht (td-height w)))
          (%td-rebuild w width height (lambda (x y) (if (and (< x wd) (< y ht)) (svref old (+ (* y wd) x)) 0)))
          (td-fit w)))))

(defun td-parse-size (text)
  "Width and height from a text such as 16x16 or \"24 32\", or NIL."
  (let ((numbers nil) (n nil))
    (loop for c across (concatenate 'string text " ")
          do (cond ((digit-char-p c) (setq n (+ (* 10 (or n 0)) (digit-char-p c))))
                   (n (push n numbers) (setq n nil))))
    (when (= (length numbers) 2) (values (cadr numbers) (car numbers)))))

;;; ---- the design as text --------------------------------------------------------------------------------------------------------

(defun tile-design-rows (w)
  (loop for y below (td-height w)
        collect (coerce (loop for x below (td-width w) collect (char *td-marks* (td-pixel w x y))) 'string)))

(defun tile-design-text (w)
  "The DEFTILES form of the design."
  (format nil "(deftiles ~A~@[ (:set ~A)~]~@[ (:palette ~A)~]~{~%  ~S~})" (td-name w) (td-set-name w) (td-palette w) (tile-design-rows w)))

(defun td-modified-p (w) (string/= (td-saved w) (tile-design-text w)))

(defun td-load (w name rows &optional buffer set palette)
  "Show the tiles NAME drawn as the strings ROWS."
  (let* ((height (length rows)) (width (length (car rows))) (problem (%td-check-size width height)))
    (when problem (error "~A: ~A" name problem))
    (unless (every (lambda (r) (= (length r) width)) rows) (error "The rows of ~A have different lengths" name))
    (let ((pixels (make-array (* width height) :initial-element 0)) (i 0))
      (dolist (r rows) (loop for c across r do (setf (svref pixels i) (gameboy::%pixel-value c)) (setq i (+ i 1))))
      (td-checkpoint w)
      (%td-restore w (list (string-downcase (string name)) width height pixels buffer (and set (string-downcase (string set))) (and palette (string-downcase (string palette)))))
      (setf (td-saved w) (tile-design-text w) (td-view-x w) 0 (td-view-y w) 0)
      (td-fit w))))

(defun td-fit (w)
  "Fit the window to the picture, once it is on the screen."
  (when (window-wm w) (game-fit-window w)))

;;; ---- DEFTILES forms in the source ----------------------------------------------------------------------------------------------

(defun %td-forms (text)
  "The DEFTILES forms that start a line of TEXT and are drawn with strings: (name start end rows set palette), in order."
  (let ((forms nil) (i 0) (pkg (find-package "GB-USER")))
    (loop
      (let ((at (search "(deftiles" text :start2 i :test #'char-equal)))
        (unless at (return (nreverse forms)))
        (setq i (+ at 9))
        (when (or (= at 0) (char= (char text (- at 1)) #\Newline))
          (let ((form (and (sexp-end text at) (%read-at text at pkg))))
            (when (and (consp form) (consp (cdr form)) (symbolp (cadr form)))
              (multiple-value-bind (set palettes rows) (gameboy::%tile-options (cddr form))
                (when (and rows (every #'stringp rows))
                  (setq i (sexp-end text at))
                  (push (list (symbol-name (cadr form)) at i rows set (car palettes)) forms))))))))))

(defun %td-string-spans (text start end)
  "Where the strings of the form between START and END are, without their quotes; comments are skipped."
  (let ((spans nil) (i start))
    (loop
      (when (>= i end) (return (nreverse spans)))
      (case (char text i)
        (#\; (setq i (or (position #\Newline text :start i) end)))
        (#\" (let ((close (position #\" text :start (+ i 1)))) (push (cons (+ i 1) close) spans) (setq i (+ close 1))))
        (t (setq i (+ i 1)))))))

(defun %td-replace (buffer start end new)
  "Replace the characters START to END of BUFFER, as an undoable change."
  (let ((a (buf-pos-of-offset buffer start)) (b (buf-pos-of-offset buffer end)))
    (buf-delete buffer (car a) (cdr a) (car b) (cdr b))
    (buf-goto buffer (car a) (cdr a))
    (buf-insert buffer new)))

(defun td-put-in-buffer (w buffer)
  "Put the design into BUFFER: over the DEFTILES form of the same name, or, if there is none, after the last DEFTILES or DEFGAME, or
at the end.  Returns :REPLACED or :ADDED."
  (let* ((text (buffer-string buffer)) (forms (%td-forms text)) (rows (tile-design-rows w))
         (old (find (td-name w) forms :key #'car :test #'string-equal)))
    (buf-undo-boundary buffer)
    (prog1
        (if old
            (destructuring-bind (name start end old-rows set palette) old
              (declare (ignore name set palette))
              (if (= (length rows) (length old-rows))
                  ;; as many rows as before: only the strings change, so the author's layout and comments stay
                  (loop for span in (reverse (%td-string-spans text start end)) for row in (reverse rows)
                        do (%td-replace buffer (car span) (cdr span) row))
                  (%td-replace buffer start end (tile-design-text w)))
              (goto-offset buffer start)
              :replaced)
            (let* ((game (let ((p (search (format nil "~%(defgame") text :test #'char-equal))) (and p (sexp-end text (+ p 1)))))
                   (after (if forms (caddr (car (last forms))) game))
                   (at (if after (or (position #\Newline text :start after) (length text)) (length text))))
              (goto-offset buffer at)
              (buf-insert buffer (format nil "~:[~;~%~]~A~:[~%~;~]" (> at 0) (tile-design-text w) after))
              (goto-offset buffer (if (> at 0) (+ at 1) 0))
              :added))
      (buf-undo-boundary buffer))))

(defun %td-lisp-buffer-p (b) (and (eq (buffer-mode b) 'lisp-mode) (not (buffer-read-only b))))

(defun %td-editors (wm) (remove-if-not (lambda (x) (typep x 'editor-window)) (wm-windows wm)))

(defun %td-target (w)
  "The editor window and buffer the design belongs in: where it came from, or else the Lisp buffer shown in the frontmost editor."
  (let* ((eds (%td-editors (window-wm w))) (from (td-buffer w)) (ed (and from (find-if (lambda (e) (member from (ed-buffers e))) eds))))
    (if ed
        (values ed from)
        (let ((e (find-if (lambda (e) (%td-lisp-buffer-p (ed-buffer e))) eds))) (values e (and e (ed-buffer e)))))))

(defun td-put-in-editor (w)
  (multiple-value-bind (ed buffer) (%td-target w)
    (if (null buffer)
        (td-message w "Open the game's file in the editor first (F9 E, then C-x C-f), or use Copy")
        (let ((how (td-put-in-buffer w buffer)))
          (ed-switch-to-buffer ed buffer)
          (setf (td-buffer w) buffer (td-saved w) (tile-design-text w))
          (td-message w "~A ~A in ~A.  Save it there with C-x C-s" (if (eq how :replaced) "Replaced" "Added") (td-name w) (buffer-name buffer))))))

(defun td-copy (w)
  (let ((text (tile-design-text w)))
    (kill-new text)
    (clipboard-copy text)
    (setf (td-saved w) text)
    (td-message w "Copied; C-y puts it into an editor")))

(defun td-define (w)
  "Define the tiles in the game being built, so that the next WRITE-ROM or PLAY-ROM uses them."
  (handler-case
      (progn (gameboy::%define-tiles (intern (string-upcase (td-name w)) "KEYWORD") (tile-design-rows w)
                                    (and (td-set-name w) (intern (string-upcase (td-set-name w)) "KEYWORD"))
                                    (and (td-palette w) (list (intern (string-upcase (td-palette w)) "KEYWORD"))))
             (td-message w "~A is now in the game being built (~A), but not in its source" (td-name w) (gameboy::%game-title gameboy::*game*)))
    (error (e) (td-message w "~A" e))))

(defun %td-game-tiles ()
  "The names of the tiles in the game being built."
  (and gameboy::*game* (sort (mapcar (lambda (s) (symbol-name (car s))) (gameboy::%game-pictures gameboy::*game*)) #'string<)))

(defun %td-choices (w)
  "The tiles that can be opened: (name rows buffer set palette), those of the source in the editor and then the others of the game."
  (multiple-value-bind (ed buffer) (if (window-wm w) (%td-target w) (values nil nil))
    (declare (ignore ed))
    (let ((l (and buffer (mapcar (lambda (f) (list (car f) (nth 3 f) buffer (nth 4 f) (nth 5 f))) (%td-forms (buffer-string buffer))))))
      (append l (loop for n in (%td-game-tiles)
                      unless (find n l :key #'car :test #'string-equal)
                        collect (let ((p (assoc (intern n "KEYWORD") (gameboy::%game-pictures gameboy::*game*))))
                                  (list n (gameboy::%tile-rows (intern n "KEYWORD")) nil (nth 4 p) (car (nth 5 p)))))))))

(defun td-open (w name)
  "Open the tiles NAME from the source or the game; if there are none, start a design of that name."
  (let ((c (find (string name) (%td-choices w) :key #'car :test #'string-equal)))
    (if c
        (td-load w (car c) (cadr c) (caddr c) (cadddr c) (nth 4 c))
        (progn (td-rename w (string name)) (td-message w "~A is new" (td-name w))))))

(defun td-rename (w name)
  (let ((name (string-downcase (string-trim " " name))))
    (if (and (> (length name) 0) (alpha-char-p (char name 0))
             (every (lambda (c) (or (alphanumericp c) (find c "-+*/<>=_!?%&"))) name))
        (progn (td-checkpoint w) (setf (td-name w) name))
        (td-message w "A name starts with a letter and has no spaces"))))

;;; ---- typing a line, and menus ----------------------------------------------------------------------------------------------------

(defun td-ask (w label initial function) (setf (td-prompt w) (list label initial function)))

(defun %td-prompt-key (w key)
  (destructuring-bind (label text function) (td-prompt w)
    (let ((c (key-code key)))
      (cond ((eq c :return) (setf (td-prompt w) nil) (funcall function text))
            ((eq c :escape) (setf (td-prompt w) nil))
            ((eq c :backspace) (setf (td-prompt w) (list label (subseq text 0 (max 0 (- (length text) 1))) function)))
            ((and (integerp c) (<= 32 c 126) (zerop (logand (key-mods key) (logior +ctrl+ +meta+))))
             (setf (td-prompt w) (list label (concatenate 'string text (string (code-char c))) function)))))
    t))

(defun %td-menu (w items title function)
  (wm-popup-menu (window-wm w) items (+ (window-x w) 4) (+ (window-y w) 2) function :title title))

(defun td-ask-size (w)
  (td-ask w "Size (width x height): " (format nil "~Dx~D" (td-width w) (td-height w))
          (lambda (text)
            (multiple-value-bind (width height) (td-parse-size text)
              (if width (td-resize w width height) (td-message w "Write a size like 16x16"))))))

(defun td-size-menu (w)
  (%td-menu w (append (mapcar (lambda (s) (cons (format nil "~Dx~D" (car s) (cadr s)) s)) *td-sizes*) (list (cons "Other..." :other))) "Size"
            (lambda (s) (if (eq s :other) (td-ask-size w) (td-resize w (car s) (cadr s))))))

(defun td-open-menu (w)
  (let* ((names (mapcar #'car (%td-choices w))) (room (max 1 (- (wm-rows (window-wm w)) 6))))
    (flet ((by-name () (td-ask w "Open tiles named: " "" (lambda (text) (td-open w text)))))
      (cond ((null names) (td-message w "No tiles in the editor's Lisp buffer or in the game being built"))
            (t (%td-menu w (append (mapcar (lambda (n) (cons (string-downcase n) n)) (subseq names 0 (min room (length names))))
                                   (when (> (length names) room) (list (cons "Other..." :other))))
                         "Open" (lambda (n) (if (eq n :other) (by-name) (td-open w n)))))))))

;;; ---- drawing with the tools --------------------------------------------------------------------------------------------------------

(defun td-use-tool (w x y shade)
  "Use the tool at X, Y, as the space bar does: the pen clears a pixel that is already drawn; a line or a box takes two uses."
  (case (td-tool w)
    (:pen (td-checkpoint w) (td-set w x y (if (zerop (td-pixel w x y)) shade 0)))
    (:fill (td-checkpoint w) (td-fill w x y shade))
    (t (if (td-anchor w)
           (let ((points (%td-shape w x y)))
             (td-checkpoint w)
             (dolist (p points) (td-set w (car p) (cdr p) shade))
             (setf (td-anchor w) nil))
           (setf (td-anchor w) (cons x y))))))

(defun td-move (w dx dy)
  (setf (td-cx w) (max 0 (min (- (td-width w) 1) (+ (td-cx w) dx))) (td-cy w) (max 0 (min (- (td-height w) 1) (+ (td-cy w) dy))))
  (when (and (td-pen-down w) (/= (td-pixel w (td-cx w) (td-cy w)) (td-shade w)))
    (td-checkpoint w)
    (td-set w (td-cx w) (td-cy w) (td-shade w)))
  (%td-show-cursor w)
  t)

(defun %td-show-cursor (w)
  "Scroll a picture that is larger than the window so that the cursor shows."
  (when (td-origin w)
    (destructuring-bind (x0 y0 cols rows) (td-origin w)
      (declare (ignore x0 y0))
      (flet ((follow (at view room) (cond ((< at view) at) ((>= at (+ view room)) (- at room -1)) (t view))))
        (setf (td-view-x w) (follow (td-cx w) (td-view-x w) cols) (td-view-y w) (follow (td-cy w) (td-view-y w) rows))))))

(defmethod window-scroll-by ((w tile-designer) n)
  (when (td-origin w)
    (setf (td-view-y w) (max 0 (min (- (td-height w) (nth 3 (td-origin w))) (- (td-view-y w) n))))))

(defun td-next-mirror (w) (setf (td-mirror w) (case (td-mirror w) ((nil) :h) (:h :v) (:v :both) (t nil))))
(defun %td-mirror-name (w) (case (td-mirror w) ((nil) "off") (:h "left-right") (:v "top-bottom") (t "both")))
(defun td-set-tool (w tool) (setf (td-tool w) tool (td-anchor w) nil))

(defmethod game-action ((w tile-designer) action)
  (cond ((integerp action) (setf (td-shade w) action))
        ((assoc action *td-tools*) (td-set-tool w action))
        (t (case action
             (:mirror (td-next-mirror w)) (:undo (td-undo-step w)) (:redo (td-redo-step w))
             (:flip-h (td-flip w :h)) (:flip-v (td-flip w :v)) (:turn (td-turn w)) (:clear (td-clear w))
             (:grid (setf (td-grid w) (not (td-grid w))))
             (:size (td-size-menu w)) (:open (td-open-menu w))
             (:name (td-ask w "Name: " (td-name w) (lambda (text) (td-rename w text))))
             (:put (td-put-in-editor w)) (:copy (td-copy w)) (:define (td-define w))))))

(defparameter *td-keys*
  '((#\p . :pen) (#\l . :line) (#\b . :box) (#\f . :fill) (#\m . :mirror) (#\u . :undo) (#\r . :redo) (#\h . :flip-h) (#\v . :flip-v)
    (#\t . :turn) (#\c . :clear) (#\g . :grid) (#\s . :size) (#\o . :open) (#\n . :name) (#\w . :put) (#\y . :copy) (#\a . :define)
    (#\0 . 0) (#\1 . 1) (#\2 . 2) (#\3 . 3)))

(defmethod game-key ((w tile-designer) key)
  (if (td-prompt w)
      (%td-prompt-key w key)
      (let* ((c (key-code key)) (ch (%key-char key)) (shift (logtest (key-mods key) +shift+))
             (arrow (cdr (assoc c '((:up 0 -1) (:down 0 1) (:left -1 0) (:right 1 0))))))
        (cond ((and arrow shift) (td-shift w (car arrow) (cadr arrow)) t)
              (arrow (td-move w (car arrow) (cadr arrow)))
              ((or (eql ch #\Space) (eq c :return)) (td-use-tool w (td-cx w) (td-cy w) (td-shade w)) t)
              ((eq c :escape) (setf (td-anchor w) nil (td-pen-down w) nil) t)
              ((or (eq c :backspace) (eql ch #\x)) (td-checkpoint w) (td-set w (td-cx w) (td-cy w) 0) t)
              ((eql ch #\i) (setf (td-shade w) (td-pixel w (td-cx w) (td-cy w))) t)
              ((eql ch #\d) (setf (td-pen-down w) (not (td-pen-down w))) (td-move w 0 0))
              ((assoc ch *td-keys*) (game-action w (cdr (assoc ch *td-keys*))) t)
              (t nil)))))

(defun %td-pixel-at (w lx ly &optional clamp)
  "The pixel under content cell LX, LY: (x . y), or NIL outside the picture, unless CLAMP brings it to the nearest one."
  (when (td-origin w)
    (destructuring-bind (x0 y0 cols rows) (td-origin w)
      (let ((x (floor (- lx x0) 2)) (y (- ly y0)))
        (when (or clamp (and (< -1 x cols) (< -1 y rows)))
          (cons (+ (td-view-x w) (max 0 (min (- cols 1) x))) (+ (td-view-y w) (max 0 (min (- rows 1) y)))))))))

(defmethod window-mouse ((w tile-designer) kind lx ly button mods)
  (let ((p (%td-pixel-at w lx ly)))
    (case kind
      (:press
       (setf (td-stroke w) nil)
       (cond ((td-prompt w) (setf (td-prompt w) nil))
             ((null p) (call-next-method))
             (t (setf (td-cx w) (car p) (td-cy w) (cdr p))
                (case button
                  (1 (setf (td-shade w) (td-pixel w (car p) (cdr p))))
                  (t (let ((shade (if (= button 2) 0 (td-shade w))))
                       (case (td-tool w)
                         (:pen (td-checkpoint w) (td-set w (car p) (cdr p) shade) (setf (td-stroke w) (cons shade p)))
                         (:fill (td-use-tool w (car p) (cdr p) shade))
                         (t (setf (td-anchor w) p (td-stroke w) (cons shade p))))))))))
      ((:drag :release)
       (when (td-stroke w)
         (destructuring-bind (shade . last) (td-stroke w)
           (if (eq (td-tool w) :pen)
               (when (and p (eq kind :drag))
                 ;; a fast mouse skips cells: join the places it was seen
                 (dolist (q (td-line-points (car last) (cdr last) (car p) (cdr p))) (td-set w (car q) (cdr q) shade))
                 (setf (td-cx w) (car p) (td-cy w) (cdr p) (td-stroke w) (cons shade p)))
               (let ((q (%td-pixel-at w lx ly t)))
                 (setf (td-cx w) (car q) (td-cy w) (cdr q))
                 (when (eq kind :release) (td-use-tool w (car q) (cdr q) shade)))))
         (when (eq kind :release) (setf (td-stroke w) nil))))))
  t)

(defmethod game-cell-hover ((w tile-designer) lx ly)
  (let ((p (%td-pixel-at w lx ly)))
    (when p
      (format nil "~D, ~D  shade ~D   L: ~A   M: take this shade   R: erase" (car p) (cdr p) (td-pixel w (car p) (cdr p))
              (string-downcase (cdr (assoc (td-tool w) *td-tools*)))))))

;;; ---- the window ----------------------------------------------------------------------------------------------------------------------

(defmethod game-size ((w tile-designer))
  (values (+ 4 (* 2 (td-width w)) +td-panel+ (max 16 (td-width w)) 3) (max 21 (+ 4 (td-height w)))))
(defmethod game-layout ((w tile-designer) iw ih) (declare (ignore iw ih)) nil)
(defmethod game-help ((w tile-designer))
  (if (td-prompt w)
      (format nil "~A~A_" (car (td-prompt w)) (cadr (td-prompt w)))
      "Arrows, Space draw  D pen down  0-3 shade  Q close"))

(defun %td-draw-picture (w screen ix iy iw ih)
  "The picture, two cells to a pixel, at column 1; returns the column after it."
  (let* ((cols (max 1 (min (td-width w) (floor (- iw +td-panel+ 3) 2)))) (rows (max 1 (min (td-height w) (- ih 1))))
         (vx (max 0 (min (td-view-x w) (- (td-width w) cols)))) (vy (max 0 (min (td-view-y w) (- (td-height w) rows))))
         (shape (and (td-anchor w) (loop for p in (%td-shape w (td-cx w) (td-cy w)) append (%td-images w (car p) (cdr p)))))
         (shape-shade (if (td-stroke w) (car (td-stroke w)) (td-shade w))) (colors (%td-colors w)))
    (setf (td-view-x w) vx (td-view-y w) vy (td-origin w) (list 1 1 cols rows))
    (dotimes (r rows)
      (dotimes (c cols)
        (let* ((x (+ vx c)) (y (+ vy r)) (shade (if (member (cons x y) shape :test #'equal) shape-shade (td-pixel w x y)))
               (cursor (and (= x (td-cx w)) (= y (td-cy w)))) (bg (svref colors shade))
               (line (rgb 90 130 210))
               (left (and (td-grid w) (> x 0) (zerop (mod x 8)))) (under (and (td-grid w) (= 7 (mod y 8)) (< y (- (td-height w) 1)))))
          (if cursor
              (screen-draw-string screen (+ iy 1 r) (+ ix 1 (* 2 c)) "[]" (if (< shade 2) (rgb 190 20 20) (rgb 255 220 90)) bg +bold+)
              (progn (screen-put screen (+ iy 1 r) (+ ix 1 (* 2 c)) (if left #x258F 32) line bg (if under +underline+ 0))
                     (screen-put screen (+ iy 1 r) (+ ix 2 (* 2 c)) 32 line bg (if under +underline+ 0)))))))
    (when (or (< cols (td-width w)) (< rows (td-height w)))
      (game-text screen iy (+ ix 1) (format nil "~D-~D, ~D-~D of ~Dx~D" vx (+ vx cols -1) vy (+ vy rows -1) (td-width w) (td-height w))
                 (tc :fg) (tc :bg) +dim+ (+ ix iw)))
    (+ 1 (* 2 cols))))

(defun %td-draw-preview (w screen row col bottom right)
  "The picture in its own proportions, two pixels to a cell, repeated as often as there is room (at most twice each way)."
  (let* ((colors (%td-colors w)) (wd (td-width w)) (ht (td-height w)) (across (min 2 (floor (- right col) wd))) (down (min 2 (floor (* 2 (- bottom row)) ht))))
    (when (and (> across 0) (> down 0))
      (dotimes (r (floor (* down ht) 2))
        (dotimes (c (* across wd))
          (screen-put screen (+ row r) (+ col c) #x2580 (svref colors (td-pixel w (mod c wd) (mod (* 2 r) ht)))
                      (svref colors (td-pixel w (mod c wd) (mod (+ 1 (* 2 r)) ht))) 0)))
      t)))

(defmethod game-draw-text ((w tile-designer) screen ix iy iw ih)
  (let* ((limit (+ ix iw)) (fg (tc :fg)) (bg (tc :bg)) (px (+ 1 (%td-draw-picture w screen ix iy iw ih))) (row 1))
    (flet ((buttons (&rest specs)
             (when (< row ih)
               (let ((col px))
                 (loop for (label action active) in specs do (setq col (game-button w screen ix iy row col label action limit active)))))
             (setq row (+ row 1))))
      (game-text screen iy (+ ix px) (format nil "~A~A" (td-name w) (if (td-modified-p w) " *" "")) fg bg +bold+ limit)
      (game-text screen (+ iy 1) (+ ix px) (format nil "~Dx~D: ~D tile~:P" (td-width w) (td-height w) (floor (* (td-width w) (td-height w)) 64)) fg bg 0 limit)
      (setq row 3)
      ;; the shades: the one in use is marked
      (when (< row ih)
        (dotimes (s 4)
          (let ((col (+ px (* s 6))) (on (= s (td-shade w))))
            (when (<= (+ ix col 5) limit)
              (screen-draw-string screen (+ iy row) (+ ix col) (format nil (if on "<~D~A>" " ~D~A ") s (char *td-marks* s))
                                  (%td-ink (svref (%td-colors w) s)) (svref (%td-colors w) s) (if on +bold+ 0))
              (setf (game-buttons w) (cons (list row col (+ col 4) s (format nil "draw with shade ~D" s)) (game-buttons w)))))))
      (setq row 5)
      (apply #'buttons (mapcar (lambda (tool) (list (cdr tool) (car tool) (eq (td-tool w) (car tool)))) *td-tools*))
      (buttons (list (format nil "Mirror: ~A" (%td-mirror-name w)) :mirror (and (td-mirror w) t)))
      (buttons '("Undo" :undo) '("Redo" :redo) '("Clear" :clear))
      (buttons '("H flip" :flip-h) '("V flip" :flip-v) '("Turn" :turn))
      (buttons '("Size" :size) '("Name" :name) (list "Grid" :grid (td-grid w)))
      (setq row (+ row 1))
      (buttons '("Open" :open) '("Write to editor" :put))
      (buttons '("Copy (Y)" :copy) '("Add to game" :define))
      (setq row (+ row 1))
      ;; the picture as it will look: beside the panel, or below it
      (let ((right (+ ix iw)))
        (or (%td-draw-preview w screen (+ iy 1) (+ ix px +td-panel+) (+ iy ih) right)
            (%td-draw-preview w screen (+ iy row) (+ ix px) (+ iy ih) right)))
      (when (td-pen-down w) (game-text screen (+ iy 1) (+ ix px 16) "PEN DOWN" fg bg +reverse+ limit)))))

(defmethod window-close ((w tile-designer))
  (cond ((and (td-modified-p w) (not (td-closing w)))
         (setf (td-closing w) t)
         (td-message w "~A has changes that are nowhere else: W puts them in the editor.  Close again to lose them" (td-name w)))
        (t (call-next-method))))

(defmethod window-quit-warning ((w tile-designer)) (and (td-modified-p w) (format nil "changed tiles ~A" (td-name w))))
(defmethod window-package ((w tile-designer)) (find-package "GB-USER"))

;;; ---- opening it ------------------------------------------------------------------------------------------------------------------------

(defun open-tile-designer (wm &key name size)
  "Open a Tile Designer, with the tiles NAME if the editor's buffer or the game has them, or an empty design of SIZE (width height)."
  (let ((w (make-instance 'tile-designer :title "Tile Designer" :x 2 :y 0)))
    (when size
      (let ((problem (%td-check-size (car size) (cadr size)))) (when problem (error "~A" problem)))
      (td-resize w (car size) (cadr size)))
    (wm-add-window wm w)
    (when name (td-open w name))
    (setf (td-undo w) nil (td-redo w) nil (td-saved w) (tile-design-text w))
    (game-fit-window w)
    w))

(defun %td-design-form (ed)
  "Open the DEFTILES form at the cursor of editor ED in a Tile Designer."
  (let* ((b (ed-buffer ed)) (at (point-offset b)) (form (find-if (lambda (f) (<= (cadr f) at (caddr f))) (%td-forms (buffer-string b)))))
    (if form
        (let ((w (open-tile-designer (window-wm ed))))
          (td-load w (car form) (nth 3 form) b (nth 4 form) (nth 5 form))
          (setf (td-undo w) nil))
        (ed-message* ed "The cursor is not in a DEFTILES form drawn with strings (:Design Tiles starts a new one)"))))

(defcmd design-tiles (ed arg) (declare (ignore arg)) (%td-design-form ed))
(bind-lisp "C-c C-t" 'design-tiles)

(define-command (design-tiles :documentation "Draw tiles for a Game Boy game in a window: a name, and a size such as 16x16 for new ones")
    ((name word :default "new") (size word :default "8x8"))
  (if (null *wm*)
      (format t "~&The Tile Designer runs in the window system (bin/neogenera --ui).~%")
      (multiple-value-bind (width height) (td-parse-size size)
        (if width
            (open-tile-designer *wm* :name (if (string-equal name "new") nil name) :size (list width height))
            (format t "~&Write the size like 16x16.~%")))))

(define-select-activity #\A "Game Boy tile art" (lambda (w) (typep w 'tile-designer)) (lambda (wm) (open-tile-designer wm)))

(defun gameboy:design-tiles (&optional name (width 8) (height 8))
  "Open the Tile Designer on the tiles NAME, or on an empty design WIDTH x HEIGHT pixels."
  (if *wm*
      (open-tile-designer *wm* :name (and name (string name)) :size (list width height))
      (error "The Tile Designer runs in the window system (bin/neogenera --ui)")))
