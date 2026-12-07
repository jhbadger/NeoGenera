;;;; 50-zil-toolkit.lisp -- the ZIL Tool Kit: the built-in library, compiling and playing games, saved games, the ZIL
;;;; package and the Listener commands.
;;;;
;;;; A game is compiled in a fresh MDL world (ZIL-RESET): its files are read and their top-level forms evaluated, which
;;;; defines the routines, objects, vocabulary and syntax; then the game is built (45-zil-image.lisp) into a ZMACHINE
;;;; ready to run.  ZIL-PLAY runs one at the terminal or in the window Listener.  The ZILF library (zillib) is built in:
;;;; <INSERT-FILE "parser"> finds it when the game's own directory has no such file.

(in-package :cl)

;;; ---- the built-in library -------------------------------------------------------------------------------------------

(defmacro %zil-library-text (path)
  "The text of the library file PATH, read when the form is compiled (like the manuals)."
  (join-lines (read-file-lines (resolve-source-path path))))

(defmacro %zil-define-library (&rest names)
  `(setq *zil-library-files*
         (list ,@(mapcar (lambda (n) `(cons ,n (%zil-library-text ,(concatenate 'string "lisp/zil/zillib/" n)))) names))))

(%zil-define-library "parser.zil" "verbs.zil" "events.zil" "hooks.zil" "libmsg.zil" "libmsg-defaults.zil" "orphan.zil"
                     "pronouns.zil" "pseudo.zil" "scope.zil" "scoring.zil" "status.zil" "template.zil" "qq.mud")

(defvar *zil-version-string* "0.9" "The ZIL-VERSION a game sees (zillib's V-VERSION prints it).")

;;; ---- the MDL world -----------------------------------------------------------------------------------------------------
;;; Reading a game defines many atoms (the library's and the game's).  The world as it is once the tool kit is loaded is
;;; remembered, and ZIL-RESET returns to it before each game is compiled.

(defvar *zil-world-snapshot* nil)

(defun %zil-snapshot ()
  (let ((atoms nil))
    (maphash (lambda (k a) (push (list k a (zatom-gval a) (zatom-lval a) (copy-list (zatom-props a)) (zatom-oblist a)
                                       (zatom-type a) (copy-list (zatom-zil a)))
                                 atoms))
             *zil-atoms*)
    (list :atoms atoms :types (copy-list *zil-types*) :prefix *zil-prefix-macros*)))

(defun %zil-set-compiler-globals ()
  "ZIL-VERSION, and ZILCH: Infocom's games test <GASSIGNED? ZILCH> to tell their compiler from an MDL interpreter, and
ZILF sets it for them."
  (zil-setg (zil-atom "ZIL-VERSION") *zil-version-string*)
  (zil-setg (zil-atom "ZILCH") +za-t+))

(defun zil-reset ()
  "Return the MDL world to its state when the tool kit was loaded: no game, no definitions but the built-in ones."
  (let ((s *zil-world-snapshot*))
    (clrhash *zil-atoms*)
    (dolist (e (getf s :atoms))
      (destructuring-bind (k a gval lval props oblist type zil) e
        (setf (gethash k *zil-atoms*) a
              (zatom-gval a) gval (zatom-lval a) lval (zatom-props a) (copy-list props) (zatom-oblist a) oblist
              (zatom-type a) type (zatom-zil a) (copy-list zil))))
    (setq *zil-types* (copy-list (getf s :types)) *zil-prefix-macros* (getf s :prefix)
          *zil-game* nil *zenv* nil *zil-activation* nil)
    (%zil-set-compiler-globals)
    t))

;;; ---- compiling ---------------------------------------------------------------------------------------------------------

(defun zil-source-file-p (path)
  "True when PATH has a ZIL file type: .zil or .mud."
  (let ((n (string-downcase (namestring path)))) (or (%ends-with n ".zil") (%ends-with n ".mud"))))

(defun %zil-file-name (path)
  (let* ((n (namestring path)) (s (position #\/ n :from-end t)) (base (if s (subseq n (1+ s)) n)) (d (position #\. base :from-end t)))
    (if d (subseq base 0 d) base)))

(defun %zil-find-game-file (path)
  "The game file PATH names: as given (~ is the home directory), with .zil added, or either of those relative to the
NeoGenera sources (so examples/zil/... works from any directory)."
  (let ((p (%expand-home (string-trim '(#\Space #\Tab #\Newline #\Return) path))))
    (dolist (c (if (zil-source-file-p p) (list p) (list p (concatenate 'string p ".zil"))))
      (let ((f (or (probe-file c) (let ((r (resolve-source-path c))) (and (string/= r c) (probe-file r))))))
        (when (and f (not (char= #\/ (char (namestring f) (1- (length (namestring f)))))))
          (return f))))))

(defun zil-compile-file (path &key (name (%zil-file-name path)))
  "Compile the ZIL game whose main file is PATH (its INSERT-FILEs are found beside it or in the library).
Returns the game, a ZMACHINE, ready for ZIL-PLAY."
  (let ((file (namestring (or (%zil-find-game-file (namestring path)) (%zil-error "there is no file ~A" path)))))
    (zil-reset)
    (let ((*zil-compile-output* (or *zil-compile-output* *standard-output*)))
      (zil-load-file file))
    (zil-build *zil-game* :name name)))

(defun zil-compile-string (text &key (name "game"))
  "Compile the ZIL game whose source is TEXT.  Returns the ZMACHINE."
  (zil-reset)
  (let ((*zil-current-directory* nil)) (zil-load-text text name))
  (zil-build *zil-game* :name name))

;;; ---- playing -------------------------------------------------------------------------------------------------------------

(defvar *zil-show-status* nil "True to print a version 3 game's status line (room, score, moves) before each prompt.")
(defvar *zil-save-directory* nil "Where saved games go when their names are not absolute (default: the current directory).")

(defun %zil-terminal-reader ()
  "A function returning the next line typed (or :EOF): in the window Listener, read with its input line."
  (let ((in *standard-input*) (out *standard-output*) (listener (and (boundp '*current-listener*) *current-listener*)))
    (lambda ()
      (finish-output out)
      (if (and listener (fboundp '%interactive-listener-p) (funcall '%interactive-listener-p listener out) (fboundp '%pascal-listener-line))
          (funcall '%pascal-listener-line listener)
          (read-line in nil :eof)))))

(defun %zil-save-path (name game)
  (let* ((n (string-trim '(#\Space #\Tab #\Newline #\Return) name)) (n (if (string= n "") (concatenate 'string game ".zsav") n))
         (n (if (find #\. n) n (concatenate 'string n ".zsav"))))
    (if (or (char= (char n 0) #\/) (char= (char n 0) #\~) (null *zil-save-directory*))
        (%expand-home n)
        (concatenate 'string *zil-save-directory* n))))

(defun %zil-ask (reader prompt)
  (format t "~A" prompt) (finish-output)
  (let ((x (funcall reader))) (if (stringp x) x "")))

(defun zil-write-saved-game (path data)
  "Write the saved game DATA (the plist ZM-SAVE gives) to the file PATH."
  (with-open-file (o path :direction :output :if-exists :supersede :if-does-not-exist :create)
    (let ((*package* (find-package "COMMON-LISP")) (*print-readably* nil))
      (format o ";;; A saved ZIL game: the input that led to it.~%")
      (prin1 data o) (terpri o)))
  t)

(defun zil-read-saved-game (path)
  "The saved game data in the file PATH, or NIL."
  (when (probe-file path)
    (with-open-file (i path) (let ((*package* (find-package "COMMON-LISP")) (*read-eval* nil)) (read i nil nil)))))

(defun %zil-print-status (room score moves time-p)
  (if (eq time-p :lines)
      (dolist (l room) (format t "~A~%" (string-right-trim " " l)))
      (format t "[~A~40T~:[Score: ~D  Moves: ~D~;Time: ~D:~2,'0D~]]~%" room time-p score moves)))

(defun zil-play (game &key input (seed (random 1000000)) (status *zil-show-status*))
  "Play the GAME: a ZMACHINE, or the path of a game to compile.  Its input comes from INPUT (a list of lines, a stream,
or a function returning lines and :EOF at the end), by default from the terminal or the window Listener.  SAVE and
RESTORE ask for a file name."
  (let* ((m (if (zmachine-p game) game (zil-compile-file game)))
         (reader (cond ((null input) (%zil-terminal-reader))
                       ((functionp input) input)
                       ((streamp input) (lambda () (read-line input nil :eof)))
                       ((listp input) (let ((lines input)) (lambda () (if lines (let ((l (pop lines))) (format t "~A~%" l) l) :eof))))
                       (t (error "ZIL-PLAY: the input ~S is not a list, stream or function" input)))))
    (setf (zmachine-out m) *standard-output*
          (zmachine-input-fn m) reader
          (zmachine-status-fn m) (and status #'%zil-print-status)
          (zmachine-save-fn m) (lambda (data)
                                 (let ((path (%zil-save-path (%zil-ask reader (format nil "Save to file (~A.zsav): " (zmachine-name m)))
                                                             (zmachine-name m))))
                                   (handler-case (zil-write-saved-game path data) (error () nil))))
          (zmachine-restore-fn m) (lambda ()
                                    (let ((path (%zil-save-path (%zil-ask reader (format nil "Restore from file (~A.zsav): " (zmachine-name m)))
                                                                (zmachine-name m))))
                                      (handler-case (zil-read-saved-game path) (error () nil)))))
    (handler-case (progn (zm-run m :seed seed) (fresh-line) t)
      (zil-runtime-error (e)
        (format t "~&~%ZIL error~@[ in ~A~]: ~A~%" (zil-runtime-error-routine e) (zil-runtime-error-text e))
        nil))))

(defun zil-run-string (text inputs &key (seed 1))
  "Compile the game TEXT, play it with the input lines INPUTS, and return what it printed."
  (let ((m (zil-compile-string text)))
    (with-output-to-string (*standard-output*) (zil-play m :input inputs :seed seed))))

;;; ---- evaluating MDL --------------------------------------------------------------------------------------------------------

(defun zil-eval-string (text)
  "Read and evaluate the MDL forms in TEXT in the current world; returns the last value."
  (let ((v +zfalse+) (r (%make-zreader text "MDL")))
    (loop (let ((x (%zr-read r))) (cond ((eq x '%eof) (return v)) ((eq x '%none)) (t (setq v (zil-eval x))))))))

(defun zil-eval-to-string (text)
  "The printed value of evaluating the MDL TEXT, or the error."
  (handler-case (zil-unparse (zil-eval-string text))
    (zil-error (e) (format nil "Error: ~A" e))))

;;; ---- systems ---------------------------------------------------------------------------------------------------------------
;;; A ZIL file in a system is a game: loading it compiles it (the game is kept as *ZIL-LAST-GAME*).

(defvar *zil-last-game* nil "The game compiled most recently (a ZMACHINE).")

(defun zil-load-game (path)
  (setq *zil-last-game* (zil-compile-file path))
  t)

(push (list #'zil-source-file-p #'zil-load-game
            (lambda (file fasl)
              (let ((lisp-file (%string-concat fasl ".lisp")))
                (with-open-file (o lisp-file :direction :output :if-exists :supersede :if-does-not-exist :create)
                  (let ((*package* (find-package "COMMON-LISP")))
                    (format o ";;; Compiles the ZIL game ~A.~%" file)
                    (prin1 `(zil-load-game ,(namestring file)) o) (terpri o)))
                (unwind-protect (compile-file lisp-file :output-file fasl) (ignore-errors (delete-file lisp-file))))))
      *system-file-handlers*)

;;; ---- the ZIL package -------------------------------------------------------------------------------------------------------

(let ((p (or (find-package "ZIL") (%make-package "ZIL" nil nil))))
  (flet ((def (name fn) (let ((s (intern name p))) (setf (symbol-function s) fn) (export (list s) p))))
    (def "COMPILE-FILE" #'zil-compile-file)
    (def "COMPILE-STRING" #'zil-compile-string)
    (def "PLAY" #'zil-play)
    (def "RUN-STRING" #'zil-run-string)
    (def "EVAL-STRING" #'zil-eval-to-string)
    (def "RESET" #'zil-reset)
    (def "READ-SAVED-GAME" #'zil-read-saved-game)
    (def "WRITE-SAVED-GAME" #'zil-write-saved-game)
    (def "LAST-GAME" (lambda () *zil-last-game*))))

;;; ---- Listener commands -------------------------------------------------------------------------------------------------------

(defmacro %with-zil-errors (&body body)
  `(handler-case (progn ,@body)
     (zil-error (e) (format t "~&ZIL error: ~A~%" e) nil)
     (zil-runtime-error (e) (format t "~&ZIL error: ~A~%" (zil-runtime-error-text e)) nil)))

(defun %zil-describe-game (m)
  (format t "~A: version ~D, ~D routine~:P, ~D object~:P, ~D bytes~%" (zmachine-name m) (zmachine-version m)
          (length (zmachine-routines m)) (zmachine-object-count m) (length (zmachine-initial-mem m))))

(define-command (compile-zil-game :documentation "Compile a ZIL game (its main .zil file); :Play ZIL Game then plays it")
    ((path pathname :prompt "ZIL file"))
  (%with-zil-errors
    (let ((m (zil-compile-file path))) (setq *zil-last-game* m) (%zil-describe-game m))))

(define-command (play-zil-game :documentation "Play a ZIL game: a .zil file, or (with no file) the one compiled last")
    ((path pathname :prompt "ZIL file" :default ""))
  (%with-zil-errors
    (let ((m (if (string= (string-trim '(#\Space #\Tab #\Newline #\Return) path) "")
                 (or *zil-last-game* (progn (format t "No ZIL game has been compiled.~%") nil))
                 (setq *zil-last-game* (zil-compile-file path)))))
      (when m (zil-play m)))))

(define-command (zil-eval :documentation "Evaluate MDL (the language ZIL games are written in) and show the value")
    ((text string :prompt "MDL"))
  (format t "~A~%" (zil-eval-to-string text)))

(define-command (reset-zil :documentation "Forget the ZIL definitions read so far") ()
  (zil-reset) (setq *zil-last-game* nil) (format t "ZIL world reset~%"))

(define-command (show-zil-status-line :documentation "Turn the version 3 status line before each prompt on or off")
    ((state word :prompt "On or Off" :default "on"))
  (setq *zil-show-status* (and (member (string-downcase state) '("on" "yes" "t" "true") :test #'string=) t))
  (format t "ZIL status line ~:[off~;on~]~%" *zil-show-status*))

;;; ---- setting up ----------------------------------------------------------------------------------------------------------------

(setq *zil-read-eval-hook* #'zil-eval)
(%zil-set-compiler-globals)
(setq *zil-world-snapshot* (%zil-snapshot))
