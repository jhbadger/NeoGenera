;;;; 20-ep-window.lisp -- the EPUB reader window.
;;;;
;;;; An EPUB-WINDOW is an editor window (so searching, scrolling, the mark, M-x, the key help ... are all the editor's own) that shows one
;;;; chapter of a book at a time in a read-only buffer in EPUB mode.  Pictures are drawn over the rows the renderer reserved for them, with
;;;; the terminal's graphics where there are some and half blocks elsewhere.  Only three things are added to the editor's keys:
;;;;
;;;;   t         the table of contents (in the contents list: RET goes to the chapter on the line, t or q goes back to the text)
;;;;   <right>   the next chapter          <left>   the previous chapter
;;;;
;;;; and SPC / DEL page forward and back, as in a pager.  Arrow keys, PgUp, PgDn, C-v, M-v, C-s, M-<, M-> ... work as in any editor buffer.
;;;; Open a book with :EPUB file, M-x Find File (C-x C-f) on a .epub file, or from the file browser; F9 B selects an open reader.

(in-package :cl)

(defvar *epub-mode-map* (make-keymap "epub"))
(defvar *epub-toc-mode-map* (make-keymap "epub-toc"))
(setf (get 'epub-mode 'mode-keymap) *epub-mode-map* (get 'epub-mode 'mode-name) "EPUB"
      (get 'epub-toc-mode 'mode-keymap) *epub-toc-mode-map* (get 'epub-toc-mode 'mode-name) "EPUB Contents")

(defparameter *epub-toc-header-lines* 3 "Lines before the first entry in the contents buffer.")

(defclass epub-window (editor-window)
  ((book :initform nil :initarg :book :accessor epw-book)
   (chapter :initform 0 :accessor epw-chapter)
   (page :initform nil :accessor epw-page)
   (rbuf :initform nil :accessor epw-rbuf)            ; the text of the chapter
   (tbuf :initform nil :accessor epw-tbuf)            ; the contents list
   (showing :initform :text :accessor epw-showing)    ; :TEXT or :TOC
   (rkey :initform nil :accessor epw-rkey)            ; (iw ih chapter) the text was laid out for
   (jump :initform nil :accessor epw-jump)            ; (fragment) when a new chapter is waiting to be positioned
   (iw :initform 70 :accessor epw-iw)
   (ih :initform 20 :accessor epw-ih)
   (margin :initform 0 :accessor epw-margin)
   (saved-top :initform 0 :accessor epw-saved-top)))

(defmethod initialize-instance :after ((w epub-window) &rest args)
  (declare (ignore args))
  (let ((rb (make-buffer "EPUB")) (tb (make-buffer "EPUB Contents")))
    (setf (buffer-read-only rb) t (buffer-mode rb) 'epub-mode (buffer-read-only tb) t (buffer-mode tb) 'epub-toc-mode)
    (setf (epw-rbuf w) rb (epw-tbuf w) tb (ed-buffers w) (list rb tb)
          (epw-iw w) (max 20 (- (window-w w) 2)) (epw-ih w) (max 6 (- (window-h w) 3)))
    (ed-switch-to-buffer w rb)
    (when (epw-book w)
      (setf (window-title w) (format nil "EPUB: ~A" (epub-title (epw-book w)))))))

(defun %epw-text-visible-p (w) (eq (ed-buffer w) (epw-rbuf w)))

;;; ---- laying out the chapter --------------------------------------------------------------------------------------------------------

(defun epw-render (w iw ih jump-p frag)
  "Lay out the current chapter of W for a window IW x IH.  A new chapter (JUMP-P) starts at the top, or at the anchor FRAG; after a
resize the reader keeps its place in proportion."
  (let* ((book (epw-book w)) (tw (max 20 (min 80 (- iw 2)))) (margin (max 0 (floor (- iw tw) 2)))
         (page (epub-render-chapter book (epw-chapter w) tw (max 6 (- ih 4))))
         (b (epw-rbuf w)) (old-n (max 1 (buf-nlines b))) (old-line (point-line b)) (pad (%ep-spaces margin)))
    (setf (epw-page w) page (epw-margin w) margin (epw-iw w) iw (epw-ih w) ih (epw-rkey w) (list iw ih (epw-chapter w)))
    (buffer-set-text b (join-lines (if (> margin 0)
                                       (mapcar (lambda (l) (if (string= l "") l (%string-concat pad l))) (epage-lines page))
                                       (epage-lines page))))
    (let* ((anchor (and frag (cdr (assoc frag (epage-anchors page) :test #'string=))))
           (line (cond (jump-p (or anchor 0))
                       (t (min (- (buf-nlines b) 1) (floor (* old-line (buf-nlines b)) old-n))))))
      (buf-goto b line 0)
      (when (%epw-text-visible-p w) (setf (ed-top w) line))
      (unless (%epw-text-visible-p w) (setf (epw-saved-top w) line)))
    page))

(defun epw-ensure-rendered (w iw ih)
  "Lay the chapter out again if the window or the chapter changed since it was last laid out."
  (when (and (epw-book w) (not (equal (epw-rkey w) (list iw ih (epw-chapter w)))))
    (let ((jump (epw-jump w)))
      (setf (epw-jump w) nil)
      (epw-render w iw ih (and jump t) (car jump)))))

(defun epw-chapter-label (w)
  (let ((book (epw-book w)))
    (format nil "~A -- ~D/~D ~A" (epub-title book) (+ 1 (epw-chapter w)) (length (epub-spine book)) (epub-chapter-title book (epw-chapter w)))))

(defun epw-show-text (w)
  "Show the text of the chapter (leaving the contents list)."
  (unless (%epw-text-visible-p w)
    (ed-switch-to-buffer w (epw-rbuf w))
    (setf (ed-top w) (epw-saved-top w)))
  (setf (epw-showing w) :text)
  w)

(defun epw-show-chapter (w index &optional frag)
  "Go to chapter INDEX (and the anchor FRAG in it)."
  (let ((n (length (epub-spine (epw-book w)))))
    (setf (epw-chapter w) (max 0 (min (- n 1) index)))
    (setf (epw-jump w) (list frag) (epw-rkey w) nil)
    (epw-show-text w)
    (setf (buffer-name (epw-rbuf w)) (epw-chapter-label w))
    (epw-ensure-rendered w (epw-iw w) (epw-ih w))
    (ed-message* w "~A   (t contents, <- -> chapters)" (epw-chapter-label w))
    w))

;;; ---- drawing: the text, then the pictures over their reserved rows --------------------------------------------------------------------

(defun epw-draw-images (w screen ix iy)
  (let ((page (epw-page w)) (book (epw-book w)))
    (when (and page (%epw-text-visible-p w))
      (dolist (v (ed-views w))
        (when (eq (view-buffer v) (epw-rbuf w))
          (let* ((x0 (+ ix (view-rx v))) (y0 (+ iy (view-ry v))) (wd (view-rw v)) (th (view-height v)) (top (view-top v)))
            (dolist (p (epage-placements page))
              (let ((line (first p)) (rows (second p)) (cols (third p)))
                (when (and (< line (+ top th)) (> (+ line rows) top))
                  (let ((image (epub-load-image book (fourth p) cols)))
                    (unless image                                   ; a picture that cannot be shown: say what it was
                      (let* ((label (fifth p)) (y (+ y0 (- line top))) (e (utf8-prefix-end label 0 (max 1 wd))))
                        (when (and (>= y y0) (< y (+ y0 th)))
                          (screen-draw-string screen y (+ x0 (max 0 (floor (- wd (utf8-length (subseq label 0 e))) 2))) label (tc :dim) (tc :bg) 0 0 e))))
                    (when image
                      (let ((*clip-top* (max *clip-top* y0)) (*clip-bottom* (min *clip-bottom* (+ y0 th)))
                            (*clip-left* (max *clip-left* x0)) (*clip-right* (min *clip-right* (+ x0 wd))))
                        (draw-image-cells screen (+ y0 (- line top)) (+ x0 (max 0 (floor (- wd cols) 2))) image cols rows)))))))))))))

(defmethod window-draw-content ((w epub-window) screen ix iy iw ih focused)
  (when (and (> iw 0) (> ih 3))
    (epw-ensure-rendered w iw (- ih 1)))
  (call-next-method)
  (when (epw-book w)
    (setf (window-title w) (format nil "EPUB: ~A" (epub-title (epw-book w))))
    (when (> ih 3) (epw-draw-images w screen ix iy))))

;;; ---- the contents list ---------------------------------------------------------------------------------------------------------------------

(defun epw-build-toc (w)
  "Fill the contents buffer; returns the line of the entry for the current chapter."
  (let* ((book (epw-book w)) (tb (epw-tbuf w))
         ;; the entry for this chapter: the first that points at it, else the last one before it
         (cur (or (position (epw-chapter w) (epub-toc book) :key #'third)
                  (position-if (lambda (e) (<= (third e) (epw-chapter w))) (epub-toc book) :from-end t))))
    (let ((out (list ""
                     (if (> (length (epub-author book)) 0) (%string-concat "  by " (epub-author book)) "")
                     (%string-concat "  " (epub-title book))))
          (k 0))
      (dolist (e (epub-toc book))
        (setq out (cons (%string-concat (if (eql cur k) "> " "  ") (%ep-spaces (* 2 (first e))) (second e)) out) k (+ k 1)))
      (setf (buffer-read-only tb) nil)
      (buffer-set-text tb (join-lines (reverse out)))
      (setf (buffer-read-only tb) t (buffer-modified tb) nil))
    (+ *epub-toc-header-lines* (or cur 0))))

(defun epw-show-toc (w)
  (let ((line (epw-build-toc w)))
    (when (%epw-text-visible-p w) (setf (epw-saved-top w) (ed-top w)))
    (ed-switch-to-buffer w (epw-tbuf w))
    (setf (epw-showing w) :toc)
    (buf-goto (epw-tbuf w) (min line (- (buf-nlines (epw-tbuf w)) 1)) 0)
    (setf (ed-top w) (max 0 (- line 3)))
    (ed-message* w "Contents: RET goes to the chapter, t or q goes back to the text")
    w))

;;; ---- commands ------------------------------------------------------------------------------------------------------------------------------

(defun epw-step (w n)
  (let ((i (+ (epw-chapter w) n)) (count (length (epub-spine (epw-book w)))))
    (cond ((< i 0) (ed-message* w "This is the first chapter"))
          ((>= i count) (ed-message* w "This is the last chapter"))
          (t (epw-show-chapter w i)))))

(defcmd epub-next-chapter (ed arg) (when (typep ed 'epub-window) (epw-step ed (%n arg))))
(defcmd epub-previous-chapter (ed arg) (when (typep ed 'epub-window) (epw-step ed (- (%n arg)))))
(defcmd epub-toc (ed arg)
  (when (typep ed 'epub-window)
    (if (eq (epw-showing ed) :toc) (epw-show-text ed) (epw-show-toc ed))))
(defcmd epub-toc-back (ed arg) (when (typep ed 'epub-window) (epw-show-text ed)))
(defcmd epub-toc-select (ed arg)
  (when (typep ed 'epub-window)
    (let* ((i (- (point-line (epw-tbuf ed)) *epub-toc-header-lines*)) (e (and (>= i 0) (nth i (epub-toc (epw-book ed))))))
      (if e (epw-show-chapter ed (third e) (fourth e)) (ed-message* ed "Not on a chapter")))))

(dolist (b '(("t" epub-toc) ("<left>" epub-previous-chapter) ("<right>" epub-next-chapter)
             ("SPC" scroll-up-command) ("DEL" scroll-down-command)))
  (define-key *epub-mode-map* (car b) (cadr b)))
(dolist (b '(("t" epub-toc-back) ("q" epub-toc-back) ("RET" epub-toc-select) ("SPC" scroll-up-command) ("DEL" scroll-down-command)))
  (define-key *epub-toc-mode-map* (car b) (cadr b)))

;;; ---- opening books -----------------------------------------------------------------------------------------------------------------------

(defun epub-file-p (path) (and (stringp path) (%ep-ends-with ".epub" (string-downcase path))))

(defun open-epub (wm path &key (chapter 0))
  "Open the EPUB file PATH in a reader window of the window manager WM; returns the window."
  (let* ((book (epub-open path))
         (w (make-instance 'epub-window :book book :x 3 :y 1 :w (max 50 (- (wm-cols wm) 6)) :h (max 10 (- (wm-area-height wm) 2)))))
    (wm-add-window wm w)
    (setf (window-wm w) wm)
    (wm-raise wm w)
    (setf (window-title w) (format nil "EPUB: ~A" (epub-title book)))
    (epw-show-chapter w chapter)
    w))

(define-command (epub :documentation "Read an EPUB book in a window: t is the table of contents, left and right arrows change chapters")
    ((file pathname :prompt "EPUB file"))
  (if *wm*
      (handler-case (open-epub *wm* file)
        (error (e) (format t "~&~A~%" e)))
      (format t "~&The EPUB reader needs the window system~%")))

(define-window-recipe 'epub-window :epub
  (lambda (w) (list (epub-path (epw-book w)) (epw-chapter w)))
  (lambda (wm args) (open-epub wm (first args) :chapter (or (second args) 0))))

(define-select-activity #\B "Book reader" (lambda (w) (typep w 'epub-window)) nil)
