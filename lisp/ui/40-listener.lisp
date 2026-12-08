;;;; 40-listener.lisp -- the Listener window (Listener v2).
;;;;
;;;; A scrollable output pane with a multi-line input editor below it.  Features:
;;;; command history (Up/Down, M-p/M-n), Emacs-style line editing, Tab completion of
;;;; commands and symbols, automatic continuation of unbalanced forms, * ** ***,
;;;; results shown as presentations (click = default action, right = menu),
;;;; errors entering the window debugger (42-debugger.lisp) with clickable restarts and frames,
;;;; mouse-wheel/PageUp scrolling, and a mouse-documentation line.

(in-package :cl)

(defvar *result-history* nil)
(defun result (n) (nth (- n 1) (reverse *result-history*)))

(defclass listener-window (window)
  ((obuf :initform (make-obuf) :accessor lw-obuf)
   (stream :accessor lw-stream)
   (input :initform "" :accessor lw-input)
   (cursor-pos :initform 0 :accessor lw-cursor-pos)
   (history :initform nil :accessor lw-history)
   (hist-pos :initform nil :accessor lw-hist-pos)
   (kill :initform "" :accessor lw-kill)
   (pending :initform nil :accessor lw-pending)
   (scroll-back :initform 0 :accessor lw-scroll-back)
   (hover :initform nil :accessor lw-hover)
   (kbd-sel :initform nil :accessor lw-kbd-sel)     ; C-o: the presentation chosen with the keyboard
   (pkg :initform nil :accessor lw-pkg)
   (rows :initform nil :accessor lw-rows)           ; display rows from the last draw
   (vis-start :initform 0 :accessor lw-vis-start)
   (vis-count :initform 0 :accessor lw-vis-count)
   (input-top :initform 0 :accessor lw-input-top)
   (last-error :initform nil :accessor lw-last-error)
   (debug :initform nil :accessor lw-debug)          ; debugger levels in this window, innermost first
   (accepts :initform nil :accessor lw-accepts)      ; ACCEPTs waiting for input in this window, innermost first
   (read-only :initform nil :initarg :read-only :accessor lw-read-only)
   (step-cell :initform nil :accessor lw-step-cell)   ; while the stepper waits here: (decision form data), keys fill in the decision
   (lesson :initform nil :accessor lw-lesson)))

(defmethod initialize-instance :after ((w listener-window) &rest args)
  (declare (ignore args))
  (setf (lw-stream w) (make-instance 'pane-stream :obuf (lw-obuf w)))
  (setf (lw-pkg w) (find-package "COMMON-LISP-USER"))
  (with-style ((lw-stream w) :dim)
    (format (lw-stream w) "NeoGenera ~A [~A] listener.  Type :help for commands; :tutorial to learn; :doc for the manual; Tab completes; click results.~%" *ng-version* (jit-status))))

(defun %pending-prompt (pending)
  ;; PENDING = (:prompt command done specs rest); the prompt text is the 4th element of the first missing spec
  (let ((spec (car (cadddr pending)))) (cadddr spec)))

(defvar *listener-line-modes* nil
  "Listeners in a line mode: a list of (window prompt function).  While a window is in one, every line typed at it goes to
FUNCTION (called inside the Listener, so its output appears there) instead of the Lisp reader or the command parser; FUNCTION
returns :EXIT to leave the mode.  Used by interactive tool-kit loops such as :Forth.")

(defun listener-enter-line-mode (w prompt fn)
  "Put Listener W in a line mode: lines typed go to FN, the prompt shown is PROMPT."
  (setq *listener-line-modes* (cons (list w prompt fn) (remove w *listener-line-modes* :key #'car))))

(defun listener-leave-line-mode (w) (setq *listener-line-modes* (remove w *listener-line-modes* :key #'car)))

(defun %prompt-string (w)
  (when (and (assoc w *listener-line-modes*) (not (lw-accepts w)))
    (return-from %prompt-string (cadr (assoc w *listener-line-modes*))))
  (if (lw-accepts w)
      (return-from %prompt-string
        (let ((p (as-prompt (car (lw-accepts w))))) (if (string= p "") "" (%string-concat p ": ")))))   ; "": a plain line of input
  (if (lw-pending w)
      (%string-concat (%pending-prompt (lw-pending w)) ": ")
      (%string-concat (let ((n (package-name (lw-pkg w))))
                        (cond ((string= n "COMMON-LISP-USER") "CL-USER") ((string= n "COMMON-LISP") "CL") (t n)))
                      (if (lw-debug w) (format nil " debug ~D> " (length (lw-debug w))) "> "))))

;;; ---- drawing -----------------------------------------------------------------------------------------------

(defun %output-tail (w)
  "The unfinished last line of output, when the input line continues it: a program reading a plain line of input
(an ACCEPT with no prompt of its own) after writing its own prompt, such as a game's >.  Otherwise NIL."
  (let ((st (car (lw-accepts w))))
    (when (and st (string= (as-prompt st) "") (not (lw-read-only w)))
      (let ((segs (oline-rsegs (car (ob-rlines (lw-obuf w))))))
        (when segs
          (let ((text (apply #'%string-concat (mapcar #'seg-text (reverse segs)))))
            (and (= 0 (count #\Newline text)) text)))))))

(defun %tail-rows (tail width)
  "How many display rows the unfinished output line TAIL takes in a window WIDTH columns wide."
  (max 1 (ceiling (utf8-length tail) (max 1 width))))

(defun %display-prompt (w)
  "The prompt as the input line shows it: the unfinished output line it continues, if any (see %OUTPUT-TAIL)."
  (or (%output-tail w) (%prompt-string w)))

(defun %style-colors (style hover)
  "Returns (values fg bg attr) for a segment style."
  (if hover
      (values (tc :hi-fg) (tc :hi-bg) (if (= -1 (tc :hi-bg)) +reverse+ 0))
      (case style
        (:prompt (values (tc :prompt) (tc :bg) +bold+))
        (:value (values (tc :value) (tc :bg) 0))
        (:error (values (tc :error) (tc :bg) +bold+))
        (:link (values (tc :link) (tc :bg) +underline+))
        (:dim (values (tc :dim) (tc :bg) (if (= -1 (tc :dim)) +dim+ 0)))
        (:bold (values (tc :fg) (tc :bg) +bold+))
        (:em (values (tc :fg) (tc :bg) +underline+))
        (t (values (tc :fg) (tc :bg) 0)))))

(defun %input-rows (w iw)
  "The input as a list of display rows (strings), each at most IW wide; the first starts after the prompt."
  (let* ((prompt (%display-prompt w)) (text (%string-concat prompt (lw-input w))) (rows nil) (start 0))
    (loop
      (let* ((nl (%string-position-char text #\Newline start))
             (line-end (or nl (length text))) (pos start))
        (loop
          (let ((end (utf8-prefix-end text pos (max 1 iw))))
            (when (> end line-end) (setq end line-end))
            (setq rows (cons (subseq text pos end) rows))
            (setq pos end)
            (when (>= pos line-end) (return))))
        (if nl (setq start (+ nl 1)) (return))))
    (nreverse rows)))

(defun %cursor-row-col (w iw)
  "Row and column of the input cursor within the input rows."
  (%input-row-col w iw (lw-cursor-pos w)))

(defun %input-row-col (w iw offset)
  "Row and column of OFFSET in the input within the input rows."
  (let* ((prompt (%display-prompt w)) (text (%string-concat prompt (lw-input w)))
         (target (+ (length prompt) offset)) (start 0) (row 0))
    (loop
      (let* ((nl (%string-position-char text #\Newline start)) (line-end (or nl (length text))) (pos start))
        (loop
          (let ((end (min line-end (utf8-prefix-end text pos (max 1 iw)))))
            (when (and (>= target pos) (<= target end) (or (< target end) (>= end line-end)))
              (return-from %input-row-col (values row (utf8-length (subseq text pos target)))))
            (setq row (+ row 1))
            (setq pos end)
            (when (>= pos line-end) (return))))
        (if nl (setq start (+ nl 1)) (return))))
    (values row 0)))


(defun %listener-paren-offsets (w)
  "The offsets in W's input of the parenthesis at the cursor and its match, as the editor shows them; NIL when the
input is not read as Lisp (a line mode such as :Forth, or an ACCEPT)."
  (unless (or (lw-read-only w) (lw-accepts w) (assoc w *listener-line-modes*))
    (ignore-errors (string-paren-match-offsets (lw-input w) (lw-cursor-pos w)))))

(defgeneric window-word-wrap (window))
(defmethod window-word-wrap ((w listener-window)) nil)
(defgeneric window-layout-lines (window)
  (:documentation "How many of the newest lines of output the window lays out and can scroll through."))
(defmethod window-layout-lines ((w listener-window)) 800)

(defmethod window-draw-content ((w listener-window) screen ix iy iw ih focused)
  (when (and (> iw 0) (> ih 0))
    (let* ((rows (ob-layout (lw-obuf w) iw (window-layout-lines w) (window-word-wrap w)))
           (tail (%output-tail w))
           (rows (if (and tail (> (length rows) 0)) (subseq rows 0 (- (length rows) (%tail-rows tail iw))) rows))
           (nrows (length rows))
           (in-rows (if (lw-read-only w) nil (%input-rows w iw))) (n-in (if (null in-rows) 0 (min (length in-rows) (max 1 (floor ih 2)))))
           (out-h (max 0 (- ih n-in)))
           (back (max 0 (min (lw-scroll-back w) (max 0 (- nrows out-h)))))
           (end (- nrows back)) (start (max 0 (- end out-h))) (count (- end start)))
      (setf (lw-scroll-back w) back (lw-rows w) rows (lw-vis-start w) start (lw-vis-count w) count)
      (dotimes (i count)
        (dolist (ch (aref rows (+ start i)))
          (if (and (consp (second ch)) (eq (car (second ch)) :image))
              (draw-image-chunk screen (+ iy i) (+ ix (fourth ch)) (first ch) (cadr (second ch)) (caddr (second ch)) (tc :bg))
              (multiple-value-bind (fg bg attr) (%style-colors (second ch) (and (third ch) (eq (third ch) (lw-hover w))))
                (screen-draw-string screen (+ iy i) (+ ix (fourth ch)) (first ch) fg bg attr)))))
      (let ((top (+ iy (min count out-h))))
        (setf (lw-input-top w) (- top iy))
        (let ((shown (if (> (length in-rows) n-in) (nthcdr (- (length in-rows) n-in) in-rows) in-rows)) (r 0)
              (prompt-len (if tail 0 (length (%prompt-string w)))))
          (dolist (line shown)
            (if (and (= r 0) (eq shown in-rows))
                (progn (screen-draw-string screen (+ top r) ix line (tc :prompt) (tc :bg) +bold+ 0 (min prompt-len (length line)))
                       (screen-draw-string screen (+ top r) (+ ix prompt-len) line (tc :fg) (tc :bg) 0 prompt-len))
                (screen-draw-string screen (+ top r) ix line (tc :fg) (tc :bg) 0))
            (setq r (+ r 1))))
        (unless (lw-read-only w)
          (let ((skip (max 0 (- (length in-rows) n-in))))
            ;; the parenthesis at the cursor and its match stand out, as in the editor
            (when focused
              (dolist (off (%listener-paren-offsets w))
                (multiple-value-bind (prow pcol) (%input-row-col w iw off)
                  (when (and (>= (- prow skip) 0) (< (- prow skip) n-in) (< pcol iw))
                    (screen-put screen (+ top (- prow skip)) (+ ix pcol) (char-code (char (lw-input w) off))
                                (tc :sel-fg) (tc :link) (+ +bold+ (if (= -1 (tc :link)) +reverse+ 0)))))))
            (multiple-value-bind (crow ccol) (%cursor-row-col w iw)
              (when focused (setf (window-cursor w) (cons (+ top (max 0 (- crow skip))) (+ ix (min ccol (max 0 (- iw 1)))))))))))
      (setf (window-content-height w) (+ nrows n-in) (window-scroll w) start))))

(defmethod window-scroll-by ((w listener-window) n)
  (setf (lw-scroll-back w) (max 0 (+ (lw-scroll-back w) n))))

(defmethod window-resized ((w listener-window)) (setf (lw-scroll-back w) 0))
(defmethod window-package ((w listener-window)) (lw-pkg w))

;;; ---- hover and clicks --------------------------------------------------------------------------------------------

(defun %pres-at (w lx ly)
  (let ((rows (lw-rows w)))
    (when (and rows (>= ly 0) (< ly (lw-vis-count w)) (>= lx 0))
      (let* ((row (aref rows (+ (lw-vis-start w) ly))) (ch (row-chunk-at row lx)))
        (and ch (third ch))))))

(defmethod window-hover-doc ((w listener-window) lx ly)
  (setf (lw-kbd-sel w) nil)                           ; the mouse takes over from the keyboard
  (let ((p (%pres-at w lx ly)))
    (setf (lw-hover w) p)
    (and p (or (%accept-hover-doc p) (presentation-doc p)))))

(defun %run-pcmd (w cmd obj)
  (%in-listener w (lambda () (funcall (pcmd-fn cmd) obj)) (format nil "~A" (pcmd-label cmd))))

(defun %pres-act (w p button lx ly)
  "What a click with BUTTON (0 left, 1 middle, 2 right) on presentation P, at LX,LY in W, does."
  (cond ((= button 0)
         (unless (%accept-click p)              ; a click answers the input wanted, if it can
           (let ((c (default-pcommand (pres-type p)))) (when c (%run-pcmd w c (pres-object p))))))
        ((= button 1) (%insert-text w (%input-text-for (pres-object p))))
        (t (let ((cmds (applicable-pcommands (pres-type p))) (wm (window-wm w)))
             (wm-popup-menu wm (mapcar (lambda (c) (cons (pcmd-label c) c)) cmds)
                            (+ (window-x w) lx 1) (+ (window-y w) ly 1)
                            (lambda (c) (%run-pcmd w c (pres-object p)))
                            :title (string-downcase (symbol-name (pres-type p))))))))

(defmethod window-mouse ((w listener-window) kind lx ly button mods)
  (declare (ignore mods))
  (when (eq kind :press)
    (setf (lw-kbd-sel w) nil)
    (let ((p (%pres-at w lx ly)))
      (cond (p (%pres-act w p button lx ly))
            ((>= ly (lw-input-top w))
             (let ((col (- lx (utf8-length (%display-prompt w)))))
               (when (and (= ly (lw-input-top w)) (>= col 0)) (setf (lw-cursor-pos w) (min col (length (lw-input w)))))))))
    t))

;;; ---- choosing presentations with the keyboard (C-o) -----------------------------------------------------------
;;; For touch screens, where a long press is the terminal's own (Termux selects text), and for anyone who would
;;; rather not reach for the mouse: C-o picks the newest presentation in view, Tab and Shift-Tab (or the arrow
;;; keys, n and p) move between them, and Return, Space and c do what a left, right and middle click would.

(defun %visible-presentations (w)
  "(presentation lx ly) for each presentation in view, in reading order, once each (where it starts)."
  (let ((rows (lw-rows w)) (acc nil))
    (when rows
      (dotimes (i (lw-vis-count w))
        (dolist (ch (aref rows (+ (lw-vis-start w) i)))
          (let ((p (third ch)))
            (when (and p (not (find p acc :key #'car)))
              (setq acc (cons (list p (fourth ch) i) acc)))))))
    (nreverse acc)))

(defun %kbd-select (w entry n count)
  (setf (lw-kbd-sel w) (car entry) (lw-hover w) (car entry))
  (let* ((p (car entry)) (d (default-pcommand (pres-type p)))
         (left (cond ((%accept-hover-doc p) "use this") (d (pcmd-label d)) (t "-"))))
    (setf (wm-doc (window-wm w))
          (format nil "~D/~D  Return: ~A   Space: menu   c: copy to input   Tab: next   Esc: done"
                  (+ n 1) count left))))

(defun %kbd-done (w)
  (setf (lw-kbd-sel w) nil (lw-hover w) nil)
  (when (window-wm w) (setf (wm-doc (window-wm w)) nil)))

(defmethod window-pre-key ((w listener-window) key)
  (let* ((c (key-code key)) (m (key-mods key)) (ctrl (/= 0 (logand m +ctrl+))) (plain (zerop m))
         (entering (and ctrl (eql c 111))))
    (when (or entering (lw-kbd-sel w))
      (let* ((all (%visible-presentations w)) (n (length all))
             (i (position (lw-kbd-sel w) all :key #'car)))
        (cond ((and entering (lw-kbd-sel w)) (%kbd-done w) t)
              ((= n 0) (%kbd-done w)
               (when entering (setf (wm-message (window-wm w)) "No presentations in view (PageUp scrolls back)"))
               entering)
              (entering (%kbd-select w (car (last all)) (- n 1) n) t)
              ((member c '(:pgup :pgdn)) nil)              ; scroll, and stay
              ((or (and (eq c :tab) (zerop (logand m +shift+))) (eq c :down) (eq c :right) (and plain (eql c 110)) (and ctrl (eql c 110)))
               (let ((j (if i (mod (+ i 1) n) 0))) (%kbd-select w (nth j all) j n)) t)
              ((or (eq c :tab) (eq c :up) (eq c :left) (and plain (eql c 112)) (and ctrl (eql c 112)))
               (let ((j (if i (mod (- i 1) n) (- n 1)))) (%kbd-select w (nth j all) j n)) t)
              ((null i) (%kbd-done w) nil)                 ; the chosen one has gone: an ordinary key
              ((or (eq c :return) (and plain (member c '(32 109 99))))
               (let ((e (nth i all)))
                 (%kbd-done w)
                 (%pres-act w (first e) (cond ((eq c :return) 0) ((eql c 99) 1) (t 2)) (second e) (third e)))
               t)
              ((or (eq c :escape) (and ctrl (eql c 103)) (and plain (eql c 113))) (%kbd-done w) t)
              (t (%kbd-done w) nil))))))

;;; ---- editing ---------------------------------------------------------------------------------------------------------

(defun %insert-text (w text)
  (let ((in (lw-input w)) (pos (lw-cursor-pos w)))
    (setf (lw-input w) (%string-concat (subseq in 0 pos) text (subseq in pos)))
    (setf (lw-cursor-pos w) (+ pos (length text)))
    (setf (lw-scroll-back w) 0)))

(defun %input-text-for (obj)
  (let ((s (prin1-to-string obj)))
    (if (or (and (> (length s) 1) (string= (subseq s 0 2) "#<")) (%string-search "#<" s 0))
        (progn (setq *result-history* (cons obj *result-history*))
               (format nil "(result ~D)" (length *result-history*)))
        (if (or (consp obj) (and (symbolp obj) obj (not (keywordp obj)) (not (eq obj t)))) (%string-concat "'" s) s))))

(defun %delete-range (w from to)
  (let ((in (lw-input w)))
    (setf (lw-input w) (%string-concat (subseq in 0 from) (subseq in to)))
    (setf (lw-cursor-pos w) from)))

(defun %char-start (in pos)
  "Move POS back by one character (and the combining marks after it)."
  (char-start in pos))
(defun %char-end (in pos) (utf8-prefix-end in pos 1))

(defun %word-back (in pos)
  (let ((p pos))
    (loop (when (or (<= p 0) (alphanumericp (char in (- p 1)))) (return)) (setq p (- p 1)))
    (loop (when (or (<= p 0) (not (alphanumericp (char in (- p 1))))) (return)) (setq p (- p 1)))
    p))
(defun %word-forward (in pos)
  (let ((p pos) (n (length in)))
    (loop (when (or (>= p n) (alphanumericp (char in p))) (return)) (setq p (+ p 1)))
    (loop (when (or (>= p n) (not (alphanumericp (char in p)))) (return)) (setq p (+ p 1)))
    p))

(defun %balanced-p (text)
  "True when TEXT has no unclosed parenthesis or string (comments and #\\ handled)."
  (let ((depth 0) (in-string nil) (i 0) (n (length text)))
    (loop
      (when (>= i n) (return))
      (let ((c (char text i)))
        (cond (in-string (cond ((char= c #\\) (setq i (+ i 1))) ((char= c #\") (setq in-string nil))))
              ((char= c #\") (setq in-string t))
              ((char= c #\;) (loop (when (or (>= i n) (char= (char text i) #\Newline)) (return)) (setq i (+ i 1))))
              ((and (char= c #\#) (< (+ i 1) n) (char= (char text (+ i 1)) #\\)) (setq i (+ i 2)))
              ((char= c #\() (setq depth (+ depth 1)))
              ((char= c #\)) (setq depth (- depth 1)))))
      (setq i (+ i 1)))
    (and (<= depth 0) (not in-string))))

(defun %complete (w)
  (let* ((in (lw-input w)) (pos (lw-cursor-pos w)) (before (subseq in 0 pos)) (out (lw-stream w)))
    (cond
      ((lw-accepts w) (%apply-completion w (accept-completions (as-type (car (lw-accepts w))) before) 0 pos out))
      ;; answering a command's prompt for an argument
      ((and (lw-pending w) (not (assoc w *listener-line-modes*)))
       (multiple-value-bind (cands start) (complete-argument (cadddr (lw-pending w)) before)
         (if cands (%apply-completion w cands start pos out) (%complete-symbol w before pos out))))
      ((and (> (length before) 0) (char= (char before 0) #\:) (not (%string-position-char before #\Space 0)))
       (let* ((word (string-upcase (subseq before 1))) (cands (complete-command-words (list word))))
         (%apply-completion w cands 1 (length before) out)))
      ((and (> (length before) 0) (char= (char before 0) #\:))
       (let* ((toks (%split-tokens (subseq before 1)))
              (trailing (char= (char before (- (length before) 1)) #\Space))
              (tokens (if trailing (append toks (list "")) toks))
              (cands (complete-command-words (mapcar #'string-upcase tokens))))
         (if cands
             (%apply-completion w cands (- pos (length (car (last tokens)))) pos out)
             ;; an argument: complete it by its type (file names for a pathname)
             (let* ((hit (%command-at (subseq before 1)))
                    (args (and hit (< (cdr hit) (length tokens)) (%rest-after-tokens (subseq before 1) (cdr hit)))))
               (multiple-value-bind (acands start) (and args (complete-argument (cmd-args (car hit)) args))
                 (if acands
                     (%apply-completion w acands (- pos (- (length args) start)) pos out)
                     (%complete-symbol w before pos out)))))))
      (t (%complete-symbol w before pos out)))))

(defun %complete-symbol (w before pos out)
  (let ((start pos))
    (loop (when (or (<= start 0) (member (char before (- start 1)) '(#\Space #\( #\) #\' #\" #\` #\, #\Newline))) (return))
          (setq start (- start 1)))
    (let ((prefix (subseq before start pos)))
      (when (> (length prefix) 0)
        (%apply-completion w (complete-symbol-names prefix) start pos out)))))

(defun %apply-completion (w cands start end out)
  (cond ((null cands) nil)
        (t (let* ((cp (common-prefix cands)) (in (lw-input w)) (typed (- end start)))
             (when (> (length cp) typed)
               (setf (lw-input w) (%string-concat (subseq in 0 start) cp (subseq in end)))
               (setf (lw-cursor-pos w) (+ start (length cp))))
             (when (cdr cands)
               (with-style (out :dim)
                 (format out "~A~A~%" (%prompt-string w) (lw-input w))
                 (let ((col 0))
                   (dolist (c cands)
                     (when (> (+ col (length c) 2) 70) (terpri out) (setq col 0))
                     (format out "~A  " c) (setq col (+ col (length c) 2))))
                 (terpri out)))))))

(defmethod window-key ((w listener-window) key)
  (let* ((c (key-code key)) (m (key-mods key)) (ctrl (/= 0 (logand m +ctrl+))) (meta (/= 0 (logand m +meta+)))
         (in (lw-input w)) (pos (lw-cursor-pos w)))
    (cond
      ((lw-step-cell w) (%step-key w key) t)                  ; the stepper is waiting for a command here (ui/67-stepper-ui.lisp)
      ((and (integerp c) (not ctrl) (not meta) (>= c 32))
       (setf (lw-hist-pos w) nil)
       (%insert-text w (if (< c 128) (string (code-char c)) (%utf8-encode c))) t)
      ((eq c :return)
       (cond ((or (lw-pending w) (assoc w *listener-line-modes*) (= (length in) 0) (member (char (string-left-trim " " (%string-concat in " ")) 0) '(#\: #\,))
                  (%balanced-p in))
              (%submit w))
             (t (%insert-text w (string #\Newline)))) t)
      ((eq c :backspace) (when (> pos 0) (%delete-range w (%char-start in pos) pos)) t)
      ((or (eq c :delete) (and ctrl (eql c 100))) (when (< pos (length in)) (%delete-range w pos (%char-end in pos))) t)
      ((or (eq c :left) (and ctrl (eql c 98))) (setf (lw-cursor-pos w) (%char-start in pos)) t)
      ((or (eq c :right) (and ctrl (eql c 102))) (setf (lw-cursor-pos w) (min (length in) (%char-end in pos))) t)
      ((and meta (eql c 98)) (setf (lw-cursor-pos w) (%word-back in pos)) t)
      ((and meta (eql c 102)) (setf (lw-cursor-pos w) (%word-forward in pos)) t)
      ((or (eq c :home) (and ctrl (eql c 97))) (setf (lw-cursor-pos w) 0) t)
      ((or (eq c :end) (and ctrl (eql c 101))) (setf (lw-cursor-pos w) (length in)) t)
      ((and ctrl (eql c 107)) (setf (lw-kill w) (subseq in pos)) (%delete-range w pos (length in)) t)
      ((and ctrl (eql c 117)) (setf (lw-kill w) in) (%delete-range w 0 (length in)) t)
      ((and ctrl (eql c 119)) (let ((p (%word-back in pos))) (setf (lw-kill w) (subseq in p pos)) (%delete-range w p pos)) t)
      ((and ctrl (eql c 121)) (%insert-text w (lw-kill w)) t)
      ((and ctrl (eql c 108)) (ob-clear (lw-obuf w)) t)
      ((and ctrl (eql c 103))
       (when (and (lw-accepts w) (= (length in) 0)) (%abort-accept w))        ; C-g on an empty line gives up the ACCEPT
       (setf (lw-pending w) nil) (%delete-range w 0 (length in)) t)
      ((or (eq c :up) (and meta (eql c 112))) (%history-step w 1) t)
      ((or (eq c :down) (and meta (eql c 110))) (%history-step w -1) t)
      ((eq c :tab) (%complete w) t)
      ((eq c :pgup) (window-scroll-by w (max 1 (- (window-h w) 4))) t)
      ((eq c :pgdn) (window-scroll-by w (- (max 1 (- (window-h w) 4)))) t)
      ((and meta (eql c 60)) (window-scroll-by w 100000) t)
      ((and meta (eql c 62)) (setf (lw-scroll-back w) 0) t)
      ((eq c :escape) (%delete-range w 0 (length in)) t)
      (t nil))))

(defmethod window-paste ((w listener-window) text)
  ;; pasted text goes into the input as it is: its line ends do not submit it, nor do Tabs complete
  (setf (lw-hist-pos w) nil)
  (%insert-text w text))

(defun %history-step (w dir)
  (let* ((h (lw-history w)) (n (length h)) (p (lw-hist-pos w)))
    (when (> n 0)
      (let ((np (cond ((null p) (if (> dir 0) 0 nil)) (t (let ((x (+ p (if (> dir 0) 1 -1)))) (cond ((< x 0) nil) ((>= x n) (- n 1)) (t x)))))))
        (setf (lw-hist-pos w) np)
        (setf (lw-input w) (if np (nth np h) ""))
        (setf (lw-cursor-pos w) (length (lw-input w)))))))

;;; ---- evaluation --------------------------------------------------------------------------------------------------------

(defvar *internal-error-frames* '(signal error %signal-error invoke-debugger cerror warn break))

(defun %listener-call (thunk)
  "Calls THUNK for a Listener evaluation; its frame marks where the backtrace of an error stops."
  (multiple-value-list (funcall thunk)))

(defun %capture-error-frames ()
  "Backtrace at the point of an error: the signalling machinery removed from the top, and the Listener's own
frames (from the evaluation's thunk outwards) from the bottom."
  (let* ((frames (%backtrace 200)) (end (position '%listener-call frames :key #'cadr)) (last-internal nil) (i 0))
    (when end
      (setq frames (subseq frames 0 end))
      (loop (unless (and frames (null (cadr (car (last frames))))) (return)) (setq frames (butlast frames))))  ; the thunk and the typed form
    (dolist (f frames) (when (member (cadr f) *internal-error-frames*) (setq last-internal i)) (setq i (+ i 1)))
    (if last-internal (nthcdr (+ last-internal 1) frames) frames)))

(defun %print-error-block (w condition frames)
  (let ((out (lw-stream w)))
    (with-style (out :error)
      (with-output-as-presentation (out condition 'condition)
        (format out "Error: ~A" (condition-report-string condition)))
      (terpri out))
    (with-style (out :dim)
      (format out "  [~A]  :BT shows the backtrace~%" (string-downcase (symbol-name (%cls-name (class-of condition)))))
      (let ((i 0))
        (dolist (f frames)
          (when (>= i 4) (return))
          (with-output-as-presentation (out f 'frame)
            (format out "  ~D: (~A~{ ~A~})" i (%frame-name f) (mapcar #'%abbrev (caddr f))))
          (terpri out)
          (setq i (+ i 1)))))))

(defvar *listener-aborts* nil "(restart . window) for the ABORT restart of each Listener evaluation in progress, innermost first.")
(defvar *outside-listener* nil "The dynamic environment outside the innermost Listener evaluation: (stdout stderr stdin package hook).")

(defun %post-mortem (w c)
  "Report the error C in W and abandon the evaluation (the debugger is off or cannot run here)."
  (let ((frames (%capture-error-frames)))
    (setf (lw-last-error w) (cons c frames))
    (%print-error-block w c frames)
    (throw 'listener-abort nil)))

(defun %in-listener (w thunk &optional (what "") (debug t))
  "Run THUNK with output going to listener W.  An error enters the window debugger (or, with DEBUG false, is
reported in the pane); either way an abandoned THUNK returns.  Returns (values list-of-values ok-p)."
  (declare (ignorable what))
  (let ((out (lw-stream w)) (result nil) (ok nil) (wm (window-wm w))
        (level (length (lw-debug w)))
        (outside (list *standard-output* *error-output* *standard-input* *package* *debugger-hook* *current-listener*)))
    (setf (wm-busy wm) t)
    (unwind-protect
         (catch 'listener-abort
           (restart-case
               (let ((*listener-aborts* (cons (cons (find-restart 'abort) w) *listener-aborts*))
                     (*outside-listener* outside) (*current-listener* w))
                 (handler-bind ((serious-condition (lambda (c) (if debug (%window-debugger w c) (%post-mortem w c)))))
                   (let ((*standard-output* out) (*error-output* out) (*standard-input* (make-string-input-stream ""))
                         (*package* (lw-pkg w))
                         (*debugger-hook* (lambda (c hook) (declare (ignore hook)) (%window-debugger w c))))
                     (setq result (%listener-call thunk))
                     (setq ok t)
                     (setf (lw-pkg w) *package*))))
             (abort () :report (lambda (s) (if (= level 0) (write-string "Return to the Listener" s)
                                                (format s "Return to debug level ~D" level)))
               (%fresh-line w)
               (with-style (out :dim)
                 (if (= level 0) (format out "; Back to the Listener~%") (format out "; Back to debug level ~D~%" level))))))
      (setf (wm-busy wm) nil))
    (values result ok)))


(defun %multiline-string-p (v)
  "True for a string with a line break in it (a text plot, a table): it is shown as a block, not as a quoted Lisp string."
  (and (stringp v) (find #\Newline v) t))

(defun %show-value (v out)
  "Write the value V to OUT after a \"=> \" marker.  A multi-line string (such as a text plot) is shown as a block starting on its
own line, so the marker does not push its first row out of line with the others."
  (if (%multiline-string-p v)
      (progn (write-string "=>" out) (terpri out) (write-string v out))
      (progn (write-string "=> " out) (present v :stream out)))
  (terpri out))

(defun %show-values (w vals)
  (let ((out (lw-stream w)))
    (if (null vals)
        (with-style (out :dim) (format out "; No values~%"))
        (dolist (v vals)
          (with-style (out :value) (%show-value v out))))))

(defun %fresh-line (w) (unless (= 0 (ob-current-column (lw-obuf w))) (terpri (lw-stream w))))

(defun %eval-text (w text)
  (let ((pos 0))
    (loop
      (let ((rest (string-left-trim " " (subseq text pos))))
        (when (= (length rest) 0) (return))
        (setq pos (- (length text) (length rest))))
      (multiple-value-bind (read-result ok) (%in-listener w (lambda () (multiple-value-list (%read-from-string text pos))) "read" nil)
        (unless ok (return :failed))
        (let* ((pair (car read-result)) (form (car pair)))
          (when (eq form (%eof-object)) (return))
          (setq pos (cadr pair))
          (multiple-value-bind (eval-result ok2) (%in-listener w (lambda () (multiple-value-list (eval form))))
            (unless ok2 (return :failed))
            (let ((vals (car eval-result)))
              (%fresh-line w)
              (setq *** ** ** * * (car vals))
              (dolist (v vals) (setq *result-history* (cons v *result-history*)))
              (%show-values w vals)
              (when (lw-lesson w) (tutorial-observe w form vals)))))))))


(defun %input-segments (text)
  "Split a multi-line input into (:lisp . text) and (:command . line): a line that starts with : or , while no form is open is
a command (so a block copied from a manual can mix Lisp definitions and Listener commands); everything else is Lisp, cut at
the points where its forms are complete."
  (let ((segs nil) (buf nil))
    (flet ((flush ()
             (when buf
               (let ((chunk (%join-strings buf (string #\Newline))))
                 (when (> (length (string-trim '(#\Space #\Tab #\Newline) chunk)) 0) (push (cons :lisp chunk) segs)))
               (setq buf nil))))
      (dolist (line (%split-string text #\Newline))
        (let ((tr (string-left-trim '(#\Space #\Tab) line)))
          (if (and (null buf) (> (length tr) 0) (member (char tr 0) '(#\: #\,)))
              (push (cons :command tr) segs)
              (progn (setq buf (append buf (list line)))
                     (when (%balanced-p (%join-strings buf (string #\Newline))) (flush))))))
      (flush))
    (nreverse segs)))

(defun %eval-input (w text)
  "Evaluate TEXT typed at the Listener: its forms, with any command lines in it (after the first line) run as commands in order;
stops at the first error."
  (let ((segs (and (find #\Newline text) (%input-segments text))))
    (if (not (some (lambda (sg) (eq (car sg) :command)) segs))
        (%eval-text w text)
        (dolist (sg segs)
          (let ((str (cdr sg)))
            (cond ((eq (car sg) :lisp) (when (eq (%eval-text w str) :failed) (return)))
                  ((and (char= (char str 0) #\,) (fboundp 'c-eval-and-print))
                   (multiple-value-bind (r ok) (%in-listener w (lambda () (c-eval-and-print (subseq str 1)))) (declare (ignore r)) (unless ok (return))))
                  ((char= (char str 0) #\:)
                   (let ((result nil) (ok nil))
                     (multiple-value-bind (r ok1) (%in-listener w (lambda () (setq result (execute-command-line (subseq str 1)))))
                       (declare (ignore r)) (setq ok ok1))
                     (when (and (consp result) (eq (car result) :prompt)) (setf (lw-pending w) result *pending-listener* w) (return))
                     (unless ok (return))))
                  (t (when (eq (%eval-text w str) :failed) (return)))))))))

(defun %submit (w)
  (setq *debug-resumer* nil)
  (let ((text (lw-input w)) (out (lw-stream w)))
    (unless (= (length text) 0)
      (setf (lw-history w) (cons text (remove text (lw-history w) :test #'string=))))
    (setf (lw-hist-pos w) nil (lw-input w) "" (lw-cursor-pos w) 0 (lw-scroll-back w) 0)
    (with-style (out :prompt) (write-string (%prompt-string w) out))
    (write-string text out)
    (terpri out)
    (let ((trimmed (string-trim " " text)))
      (cond ((lw-accepts w) (%accept-submit w text))
            ((assoc w *listener-line-modes*)
             (let ((fn (caddr (assoc w *listener-line-modes*))) (result nil))
               (%in-listener w (lambda () (setq result (funcall fn text))))
               (when (eq result :exit) (listener-leave-line-mode w))))
            ((lw-pending w)
             (let ((pending (lw-pending w)) (result nil))
               (setf (lw-pending w) nil)
               (%in-listener w (lambda () (setq result (continue-command pending trimmed))))
               (when (and (consp result) (eq (car result) :prompt)) (setf (lw-pending w) result *pending-listener* w))))
            ((= (length trimmed) 0) nil)
            ((and (lw-debug w) (%restart-number-line trimmed)) (%debug-restart-line w trimmed))
            ((and (char= (char trimmed 0) #\,) (fboundp 'c-eval-and-print))
             (%in-listener w (lambda () (c-eval-and-print (subseq trimmed 1)))))
            ((char= (char trimmed 0) #\:)
             (let ((result nil))
               (%in-listener w (lambda () (setq result (execute-command-line (subseq trimmed 1)))))
               (when (and (consp result) (eq (car result) :prompt)) (setf (lw-pending w) result *pending-listener* w))))
            (t (%eval-input w text))))))

;;; F9 L selects a Listener (only plain ones: report windows are Listener subclasses)
(define-select-activity #\L "Listener" (lambda (w) (eq (class-of w) (find-class 'listener-window)))
  (lambda (wm) (let* ((n (count-if (lambda (w) (eq (class-of w) (find-class 'listener-window))) (wm-windows wm)))
                      (lw (make-instance 'listener-window :title (if (zerop n) "Listener" (format nil "Listener ~D" (+ n 1)))
                                                          :x (+ 2 (* 2 n)) :y (+ 1 n)
                                                          :w (max 40 (- (wm-cols wm) 6)) :h (max 8 (- (wm-area-height wm) 4)))))
                 (wm-add-window wm lw) lw)))
