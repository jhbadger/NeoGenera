;;;; 38-key-help.lisp -- C-c ? in the editor: a cheatsheet of the keys that work in this buffer.
;;;;
;;;; The sheet is built from the live keymaps, so it always matches what the keys do: first the keys of the
;;;; buffer's major mode (Lisp, C, Pascal, Forth, Prolog, ASM ...), then the global ones.  It is shown in the
;;;; read-only buffer *Keys* (C-x b returns to your buffer).  The mode-specific help that C, Pascal and ASM mode used
;;;; to keep on C-c ? (constructs valid here, describe instruction) now lives on C-c C-q.
;;;; Notebooks have their own C-c ? (the cell keys); every editor key also works inside a cell.

(in-package :cl)

(defun %keymap-entries (map prefix)
  "The bindings of MAP as a list of (key-string . command), in definition order; prefix keymaps are expanded."
  (let ((out nil))
    (dolist (cell (reverse (keymap-table map)))
      (let* ((ks (if prefix (%string-concat prefix " " (key-string (car cell))) (key-string (car cell)))) (b (cdr cell)))
        (cond ((keymap-p b) (setq out (append (reverse (%keymap-entries b ks)) out)))
              ((and b (symbolp b)) (setq out (cons (cons ks b) out))))))
    (nreverse out)))

(defun %key-help-columns (entries)
  "Lay ENTRIES (key . command) out in two columns; a list of lines."
  (let* ((n (length entries)) (half (floor (+ n 1) 2)) (left (subseq entries 0 half)) (right (nthcdr half entries)) (lines nil))
    (flet ((cell (e) (if e (format nil "  ~14A ~A" (car e) (string-downcase (symbol-name (cdr e)))) "")))
      (loop while left
            do (let ((l (cell (pop left))) (r (cell (pop right))))
                 (push (if (string= r "") l (format nil "~38A~A" l r)) lines))))
    (nreverse lines)))

(defun editor-key-help-lines (mode)
  "The lines of the key cheatsheet for a buffer in MODE."
  (let ((mm (mode-keymap mode)) (lines nil) (shown nil))
    (when mm
      (let ((es (%keymap-entries mm nil)))
        (setq shown (mapcar #'car es))
        (setq lines (append lines (list (format nil "~A mode keys" (mode-display-name mode))) (%key-help-columns es) (list "")))))
    (let ((es (remove-if (lambda (e) (member (car e) shown :test #'string=)) (%keymap-entries *global-keymap* nil))))
      (setq lines (append lines (list "Global keys") (%key-help-columns es) (list ""))))
    (append (list "Key cheatsheet   (M-x runs any command by name; C-x b switches back to your buffer)" "") lines)))

(defcmd describe-bindings (ed arg)
  (let ((b (ed-buffer ed)))
    (%show-in-buffer ed "*Keys*" (join-lines (editor-key-help-lines (buffer-mode b))))))

(bind "C-c ?" 'describe-bindings)
