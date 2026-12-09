;;;; 69-hardcopy.lisp -- Hardcopy: a file, an editor buffer or region, or the screen, as a listing on paper (a PDF file, and sent to a
;;;; printer if there is one).  After Genera's Hardcopy File, Hardcopy Buffer, Hardcopy Region and Hardcopy Screen.
;;;;
;;;;   :hardcopy file FILE [OUTPUT]     a listing of FILE: monospaced, long lines wrapped, the file's name, its length and the date at the top
;;;;   :hardcopy screen [OUTPUT]        the window system's screen as it is now, as text
;;;;   M-x hardcopy-buffer, hardcopy-region, hardcopy-file    in the editor (the PDF is named after the buffer, in the current directory)
;;;;
;;;; The PDF is written first; when *HARDCOPY-PRINTER* is a printer's name (or T for the default printer) it is then sent with the
;;;; system's `lp`.  Set it in your init file: (setq *hardcopy-printer* "laser").  :NUMBERS true puts line numbers in the margin.

(in-package :cl)

(defvar *hardcopy-printer* nil
  "NIL: a hardcopy is only written to a PDF file.  A string: the name of the printer it is also sent to (with lp -d).  T: sent to the default printer.")
(defparameter *hardcopy-width* 92 "How many characters of a line fit on a page; longer lines are wrapped.")

(defun %hardcopy-send (path printer)
  "Send the file PATH to PRINTER (a name, or T for the default printer) with lp."
  (run-tool "lp" (append (and (stringp printer) (list "-d" printer)) (list path))))

(defvar *hardcopy-send-function* #'%hardcopy-send "The function of (path printer) that sends a hardcopy to the printer; changed by tests.")

(defun %hardcopy-latin1 (s)
  "S (UTF-8 bytes) with the characters the PDF's font has kept and the others as ?: a PDF line is one byte to a character."
  (if (every (lambda (c) (< (char-code c) 128)) s)
      s
      (let ((out (make-string-output-stream)) (i 0) (n (length s)))
        (loop while (< i n)
              do (multiple-value-bind (code next) (%utf8-decode s i)
                   (write-char (if (and code (< code 256) (or (>= code 32))) (code-char code) #\?) out)
                   (setq i next)))
        (get-output-stream-string out))))

(defun %hardcopy-wrap (line width)
  "LINE (tabs expanded) cut into pieces of at most WIDTH characters, the later ones indented."
  (let ((line (with-output-to-string (o)
                (let ((col 0)) (dotimes (i (length line))
                                 (let ((c (char line i)))
                                   (if (char= c #\Tab)
                                       (let ((k (- 8 (mod col 8)))) (dotimes (j k) (write-char #\Space o)) (setq col (+ col k)))
                                       (progn (write-char c o) (setq col (+ col 1))))))))))
    (if (<= (length line) width)
        (list line)
        (let ((pieces (list (subseq line 0 width))) (pos width))
          (loop while (< pos (length line))
                do (let ((end (min (length line) (+ pos (- width 4)))))
                     (setq pieces (cons (%string-concat "    " (subseq line pos end)) pieces) pos end)))
          (nreverse pieces)))))

(defun hardcopy-pdf-lines (title text &key numbers (width *hardcopy-width*))
  "The lines for WRITE-PDF of a listing of TEXT under TITLE: the title, the length and date, a blank line, then the text, with line numbers
in the margin with NUMBERS, and lines longer than WIDTH wrapped."
  (let* ((lines (split-lines (%hardcopy-latin1 text))) (n (length lines))
         (nw (max 3 (length (princ-to-string n)))) (out nil))
    (multiple-value-bind (sec min hour day month year) (get-decoded-time)
      (declare (ignore sec))
      (setq out (list (cons :blank "")
                      (cons :text (format nil "~D line~:P, printed ~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" n year month day hour min))
                      (cons :title (%hardcopy-latin1 title)))))
    (let ((k 0))
      (dolist (l lines)
        (setq k (+ k 1))
        (let ((pieces (%hardcopy-wrap l (if numbers (- width nw 2) width))) (first t))
          (dolist (p pieces)
            (setq out (cons (cons :code (if numbers
                                            (format nil "~A  ~A" (if first (format nil "~vD" nw k) (make-string nw :initial-element #\Space)) p)
                                            p))
                            out)
                  first nil)))))
    (nreverse out)))

(defun hardcopy-text (text path &key (title "Listing") numbers (printer *hardcopy-printer*))
  "Write a listing of TEXT, under TITLE, as a PDF file at PATH, and send it to PRINTER if there is one.  Returns PATH."
  (write-pdf path (hardcopy-pdf-lines title text :numbers numbers) title)
  (when printer (funcall *hardcopy-send-function* path printer))
  path)

(defun %hardcopy-name (name)
  "A file name for the hardcopy of something called NAME: letters, digits and . - _ only, then .pdf."
  (let ((base (map 'string (lambda (c) (if (or (alphanumericp c) (member c '(#\. #\- #\_))) c #\-)) (string-trim "*" name))))
    (%string-concat (if (string= base "") "hardcopy" base) ".pdf")))

(defun hardcopy-file (file &key output numbers (printer *hardcopy-printer*))
  "A listing of the text file FILE as a PDF (OUTPUT, default: the file's name and .pdf in the current directory); returns the PDF's name."
  (unless (probe-file file) (error "HARDCOPY-FILE: there is no file ~A" file))
  (let ((text (join-lines (read-file-lines file))))
    (hardcopy-text text (or output (%hardcopy-name (path-filename file))) :title file :numbers numbers :printer printer)))

(defun hardcopy-screen (&key (wm *wm*) output numbers (printer *hardcopy-printer*))
  "The screen of window manager WM as it is now, as a text listing in a PDF (OUTPUT, default screen.pdf); returns the PDF's name."
  (unless wm (error "HARDCOPY-SCREEN: there is no window system"))
  (hardcopy-text (screen-text (wm-screen wm)) (or output "screen.pdf") :title "NeoGenera screen" :numbers numbers :printer printer))

(define-command (hardcopy-file :documentation "Make a PDF listing of a file (and print it if *hardcopy-printer* is set): :hardcopy file FILE [OUTPUT]")
    ((file pathname :prompt "File") (output pathname :default ""))
  (let ((out (hardcopy-file file :output (and (string/= output "") output))))
    (format t "~&Wrote ~A~@[, sent to ~A~]~%" out (and *hardcopy-printer* (if (stringp *hardcopy-printer*) *hardcopy-printer* "the default printer")))))

(define-command (hardcopy-screen :documentation "Make a PDF of the screen as text: :hardcopy screen [OUTPUT]")
    ((output pathname :default ""))
  (let ((out (hardcopy-screen :output (and (string/= output "") output))))
    (format t "~&Wrote ~A~%" out)))

;;; ---- in the editor -----------------------------------------------------------------------------------------------------------

(defcmd hardcopy-buffer (ed arg)
  (let* ((b (ed-buffer ed)) (name (buffer-name b)))
    (let ((out (hardcopy-text (buffer-string b) (%hardcopy-name name) :title (or (buffer-file b) name) :numbers (and arg t))))
      (ed-message* ed "Hardcopy of ~A written to ~A~@[ and sent to the printer~]" name out *hardcopy-printer*))))

(defcmd hardcopy-region (ed arg)
  (with-b (b ed)
    (multiple-value-bind (l1 c1 l2 c2) (region-bounds b)
      (if (null l1)
          (ed-message* ed "No region")
          (let ((out (hardcopy-text (%raw-text b l1 c1 l2 c2) (%hardcopy-name (%string-concat (buffer-name b) "-region")) :title (format nil "~A (region)" (buffer-name b)) :numbers (and arg t))))
            (ed-message* ed "Hardcopy of the region written to ~A~@[ and sent to the printer~]" out *hardcopy-printer*))))))

(defcmd hardcopy-file (ed arg)
  (ed-read-string ed "Hardcopy file: " (lambda (path) (when (> (length path) 0) (ed-message* ed "Hardcopy of ~A written to ~A" path (hardcopy-file path :numbers (and arg t)))))
                  :completer #'file-completions))
