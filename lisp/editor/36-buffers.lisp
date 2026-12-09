;;;; 36-buffers.lisp -- Edit Buffers: the editor's buffers as a list you can act on, after Genera's Zmacs.
;;;;
;;;; M-x Edit Buffers (C-x C-b; M-x List Buffers is the old plain listing) shows one line per buffer -- a flag column, a modified mark, the
;;;; buffer's name, its size, its mode and its file -- in a read-only *Edit Buffers* buffer with these keys:
;;;;
;;;;   RET or f   select the buffer on this line        s   flag it to be saved        k   flag it to be killed
;;;;   u          remove the flag                       ~   say it is unmodified       x   do what the flags say
;;;;   n p        next / previous line                  g   refresh the list           q   leave the list
;;;;
;;;; Killing asks first when a buffer is modified; saving a buffer that visits no file is reported, not an error.

(in-package :cl)

(defvar *buffers-mode-map* (make-keymap "buffers"))
(setf (get 'buffers-mode 'mode-keymap) *buffers-mode-map*
      (get 'buffers-mode 'mode-name) "Buffers")

(defun %buffer-mode-name (b) (let ((m (buffer-mode b))) (if m (mode-display-name m) "Fundamental")))

(defun %buffer-list-line (b flag)
  (format nil "~A ~A ~24A ~7@A  ~12A ~A" flag (if (buffer-modified b) "*" " ") (buffer-name b)
          (%format-size (length (buffer-string b))) (%buffer-mode-name b) (or (buffer-file b) "")))

(defun edit-buffers-refresh (ed lb &optional flags)
  "Redraw the list in LB (the *Edit Buffers* buffer) for the buffers of ED.  FLAGS is an alist (buffer . character)
of the flags to keep."
  (let ((bufs (remove lb (ed-buffers ed))))
    (setf (buf-local lb 'edit-buffers-list) bufs)
    (setf (buffer-read-only lb) nil)
    (buffer-set-text lb (join-lines (cons "  Buffers  (RET select, s save, k kill, u unflag, ~ unmodify, x execute, q quit)"
                                          (mapcar (lambda (b) (%buffer-list-line b (string (or (cdr (assq b flags)) #\Space)))) bufs))))
    (setf (buffer-read-only lb) t (buffer-mode lb) 'buffers-mode (buffer-modified lb) nil)
    lb))

(defun %edit-buffers-flags (lb)
  "The flags now showing in LB: an alist (buffer . character), spaces left out."
  (let ((acc nil) (i 1))
    (dolist (b (buf-local lb 'edit-buffers-list))
      (when (and (< i (buf-nlines lb)) (char/= (char (buf-line lb i) 0) #\Space)) (setq acc (cons (cons b (char (buf-line lb i) 0)) acc)))
      (setq i (+ i 1)))
    acc))

(defun edit-buffers-buffer-at-point (lb)
  (let ((i (- (point-line lb) 1)) (bufs (buf-local lb 'edit-buffers-list)))
    (and (>= i 0) (< i (length bufs)) (nth i bufs))))

(defcmd edit-buffers (ed arg)
  (let ((lb (ed-get-buffer ed "*Edit Buffers*" t)))
    (edit-buffers-refresh ed lb)
    (ed-switch-to-buffer ed lb)
    (when (> (buf-nlines lb) 1) (buf-goto lb 1 0))
    lb))

(defun %edit-buffers-flag (ed ch)
  (with-b (lb ed)
    (let ((b (edit-buffers-buffer-at-point lb)) (l (point-line lb)))
      (if (null b)
          (ed-message* ed "Not on a buffer")
          (let ((line (buf-line lb l)))
            (setf (buffer-read-only lb) nil)
            (setf (aref (buffer-lines lb) l) (%string-concat (string ch) (subseq line 1)))
            (setf (buffer-read-only lb) t (buffer-modified lb) nil)
            (buf-move-vertically lb 1)
            (when (< (point-line lb) 1) (buf-goto lb 1 0)))))))

(defcmd edit-buffers-save-flag (ed arg) (%edit-buffers-flag ed #\S))
(defcmd edit-buffers-kill-flag (ed arg) (%edit-buffers-flag ed #\K))
(defcmd edit-buffers-unflag (ed arg) (%edit-buffers-flag ed #\Space))
(defcmd edit-buffers-select (ed arg)
  (with-b (lb ed) (let ((b (edit-buffers-buffer-at-point lb)))
                    (if b (progn (ed-switch-to-buffer ed b) (ed-message* ed "~A" (buffer-name b))) (ed-message* ed "Not on a buffer")))))
(defcmd edit-buffers-unmodify (ed arg)
  (with-b (lb ed) (let ((b (edit-buffers-buffer-at-point lb)))
                    (when b (setf (buffer-modified b) nil)
                          (edit-buffers-refresh ed lb (%edit-buffers-flags lb)) (buf-move-vertically lb 1)))))
(defcmd edit-buffers-next-line (ed arg) (with-b (b ed) (buf-move-vertically b 1) (when (< (point-line b) 1) (buf-goto b 1 0))))
(defcmd edit-buffers-previous-line (ed arg) (with-b (b ed) (buf-move-vertically b -1) (when (< (point-line b) 1) (buf-goto b (min 1 (- (buf-nlines b) 1)) 0))))
(defcmd edit-buffers-refresh-command (ed arg) (with-b (lb ed) (edit-buffers-refresh ed lb (%edit-buffers-flags lb))))
(defcmd edit-buffers-quit (ed arg) (run-editor-command ed 'kill-buffer nil))

(defun %edit-buffers-do (ed lb)
  "Carry out the flags of LB: save the S buffers, kill the K ones."
  (let* ((flags (%edit-buffers-flags lb)) (saved 0) (killed 0) (skipped nil))
    (dolist (f flags)
      (when (and (char= (cdr f) #\S) (member (car f) (ed-buffers ed)))
        (if (buffer-file (car f)) (progn (ed-save-buffer ed (car f)) (setq saved (+ saved 1))) (setq skipped (cons (buffer-name (car f)) skipped)))))
    (dolist (f flags)
      (when (and (char= (cdr f) #\K) (member (car f) (ed-buffers ed)))
        (let ((b (car f)))
          (setf (ed-buffers ed) (remove b (ed-buffers ed)))
          (ed-forget-buffer ed b (or (car (ed-buffers ed)) (ed-get-buffer ed "*scratch*" t)))
          (setq killed (+ killed 1)))))
    (edit-buffers-refresh ed lb)
    (ed-message* ed "Saved ~D, killed ~D~@[; no file to save ~{~A~^, ~}~]" saved killed (reverse skipped))))

(defcmd edit-buffers-execute (ed arg)
  (with-b (lb ed)
    (let* ((flags (%edit-buffers-flags lb))
           (dirty (remove-if-not (lambda (f) (and (char= (cdr f) #\K) (buffer-modified (car f)))) flags)))
      (cond ((null flags) (ed-message* ed "No buffers flagged"))
            (dirty
             (ed-read-string ed (format nil "~D flagged buffer~:P modified; kill anyway? (yes or no) " (length dirty))
                             (lambda (ans) (if (string= ans "yes") (%edit-buffers-do ed lb) (ed-message* ed "Cancelled")))))
            (t (%edit-buffers-do ed lb))))))

(bind "C-x C-b" 'edit-buffers)

(dolist (b '(("n" edit-buffers-next-line) ("p" edit-buffers-previous-line) ("<down>" edit-buffers-next-line) ("<up>" edit-buffers-previous-line)
             ("<return>" edit-buffers-select) ("f" edit-buffers-select) ("s" edit-buffers-save-flag) ("k" edit-buffers-kill-flag)
             ("u" edit-buffers-unflag) ("~" edit-buffers-unmodify) ("x" edit-buffers-execute) ("g" edit-buffers-refresh-command)
             ("q" edit-buffers-quit)))
  (define-key *buffers-mode-map* (car b) (cadr b)))
