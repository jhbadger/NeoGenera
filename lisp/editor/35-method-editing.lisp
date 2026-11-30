;;;; 35-method-editing.lisp -- Edit Methods, Edit Combined Methods, List Methods, List Combined Methods.
;;;;
;;;; The Zmacs commands of the Flavor Examiner, for flavors and for CLOS.  Edit Methods asks for an operation (a message
;;;; such as :describe, or a generic function such as print-object), finds every method for it on any flavor and
;;;; any class, and visits the source of the first; Next Possibility (C-.) moves to the next.  Edit Combined Methods asks
;;;; for an operation and then a flavor or class, and visits the methods that make up that flavor's or class's handler,
;;;; in the order they would run.  The List versions put the methods in a *Possibilities* buffer instead of going to the
;;;; first one; each of its lines can be visited.
;;;;
;;;; A method's source is found by the file positions the compiler and the editor record for definitions (see
;;;; DEFINITION-LOCATIONS): the methods of a generic function are recorded under its name, those of a flavor under the
;;;; flavor's name.  Several methods share a name, so each candidate position is read and its form compared with the
;;;; method (flavor, type and message; or qualifiers and specializers).  A method DEFFLAVOR or DEFCLASS makes (an
;;;; accessor, a gettable instance variable) has no definition of its own: its possibility visits the DEFFLAVOR or
;;;; DEFCLASS.

(in-package :cl)

(defvar *section-cache* nil
  "Alist ((file . length) . sections) used while one command looks up several methods in the same files.")

(defun %source-text (ed path)
  "The text of the file PATH: the contents of the editor buffer visiting it if there is one, else the file."
  (let ((resolved (resolve-source-path path)))
    (let ((b (find-if (lambda (b) (and (buffer-file b) (equal (buffer-file b) resolved))) (ed-buffers ed))))
      (if b (buffer-string b) (join-lines (read-file-lines resolved))))))

(defun %file-sections (ed path)
  (let* ((text (%source-text ed path)) (key (cons path (length text)))
         (hit (assoc key *section-cache* :test #'equal)))
    (if hit
        (cdr hit)
        (let ((secs (text-sections text)))
          (setq *section-cache* (cons (cons key secs) *section-cache*))
          secs))))

(defun %name-key (x)
  "X (a symbol, or a list of them) with the symbols replaced by their names, so forms read in different packages compare."
  (cond ((symbolp x) (symbol-name x))
        ((consp x) (cons (%name-key (car x)) (%name-key (cdr x))))
        (t x)))

(defun %form-flavor-key (form)
  "For a DEFMETHOD, DEFWHOPPER or DEFWRAPPER form of a flavor method: (owner type message) as name strings, TYPE \"\" when
the method is primary; NIL if FORM is not one."
  (let ((head (and (consp form) (symbolp (car form)) (symbol-name (car form)))) (spec (and (consp form) (consp (cdr form)) (cadr form))))
    (when (and head (consp spec) (every #'symbolp spec))
      (cond ((member head '("DEFWHOPPER" "DEFWRAPPER") :test #'string=)
             (let ((a (car spec)) (b (cadr spec)))
               (if (keywordp a) (list (symbol-name b) "WHOPPER" (symbol-name a)) (list (symbol-name a) "WHOPPER" (symbol-name b)))))
            ((string= head "DEFMETHOD")
             (let ((n (length spec)))
               (cond ((= n 2) (list (symbol-name (car spec)) "" (symbol-name (cadr spec))))
                     ((= n 3) (list (symbol-name (car spec))
                                    (if (string= (symbol-name (cadr spec)) "WRAPPER") "WHOPPER" (symbol-name (cadr spec)))
                                    (symbol-name (caddr spec))))
                     ((= n 4) (list (symbol-name (car spec)) (format nil "CASE ~A" (symbol-name (cadddr spec))) (symbol-name (caddr spec))))
                     (t nil))))
            (t nil)))))

(defun %form-clos-key (form)
  "For a CLOS DEFMETHOD form: (name qualifiers specializers) with names as strings; NIL if FORM is not one."
  (when (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "DEFMETHOD") (consp (cdr form))
             (or (symbolp (cadr form)) (and (consp (cadr form)) (string= (symbol-name (car (cadr form))) "SETF"))))
    (let ((rest (cddr form)) (quals nil))
      (loop (if (and rest (not (listp (car rest)))) (progn (setq quals (cons (car rest) quals)) (setq rest (cdr rest))) (return)))
      (let ((ll (car rest)) (specs nil))
        (dolist (p ll)
          (cond ((member p '(&optional &rest &key &aux &body &allow-other-keys)) (return))
                ((and (consp p) (consp (cdr p)))
                 (setq specs (cons (if (consp (cadr p)) "EQL" (%name-key (cadr p))) specs)))
                (t (setq specs (cons "T" specs)))))
        (list (%name-key (cadr form)) (%name-key (reverse quals)) (reverse specs))))))

(defun %method-matches-form-p (m form)
  (if (eq (exm-kind m) :flavor)
      (let ((k (%form-flavor-key form)))
        (and k (string= (car k) (symbol-name (exm-owner m)))
             (string= (cadr k) (let ((q (car (exm-qualifiers m)))) (cond ((null q) "") ((consp q) (format nil "CASE ~A" (symbol-name (cadr q)))) (t (symbol-name q)))))
             (string= (caddr k) (symbol-name (exm-operation m)))))
      (let ((k (%form-clos-key form)))
        (and k (equal (car k) (%name-key (exm-operation m)))
             (equal (cadr k) (%name-key (exm-qualifiers m)))
             (equal (caddr k) (mapcar (lambda (s) (if (consp s) "EQL" (symbol-name s))) (exm-specializers m)))))))

(defun method-source-location (ed m)
  "Where the source of the EXAMINED-METHOD M is: (values file position), or NIL when no source is recorded.  For a method
the system made itself (an accessor, a gettable instance variable) the position is that of the class or flavor definition,
and the third value is :DEFINER."
  (let* ((name (if (eq (exm-kind m) :flavor) (exm-owner m) (exm-operation m)))
         (locs (and name (or (symbolp name) (consp name)) (definition-locations name))))
    (dolist (l locs)
      (when (member (car l) '(:method))
        (let ((sec (find (caddr l) (%file-sections ed (cadr l)) :key #'sec-start)))
          (when sec
            (multiple-value-bind (form next ok) (%read-at (sec-text sec) 0 (sec-package sec))
              (declare (ignore next))
              (when (and ok (%method-matches-form-p m form)) (return-from method-source-location (values (cadr l) (caddr l)))))))))
    ;; no definition of its own: the DEFFLAVOR or DEFCLASS that gave rise to it
    (let* ((owner (exm-owner m)) (dl (and owner (symbolp owner) (definition-locations owner))))
      (dolist (l dl)
        (when (member (car l) '(:flavor :class))
          (return-from method-source-location (values (cadr l) (caddr l) :definer)))))
    nil))

(defun %method-possibility (m)
  (let ((label (format nil "~A ~A~A" (%ex-string (exm-operation m)) (examined-method-label m)
                       (if (examined-method-automatic-p m) (if (eq (exm-kind m) :flavor) "  (made by defflavor)" "  (made by defclass)") ""))))
    (make-possibility label
                      (lambda (ed)
                        (let ((*section-cache* nil))
                          (multiple-value-bind (file pos note) (method-source-location ed m)
                            (if file
                                (progn (ed-goto-location ed file pos)
                                       (when (eq note :definer)
                                         (ed-message* ed "~A has no definition of its own: this is where it comes from" label)))
                                (ed-message* ed "No source recorded for ~A" label))))))))

(defun edit-methods (ed operation &key (go t))
  "Make the methods for OPERATION (a message or a generic function name), on every flavor and class, the editor's
possibilities.  With GO visit the first, else just list them."
  (let ((ms (operation-methods operation)))
    (if (null ms)
        (ed-message* ed "There are no methods for ~A" operation)
        (ed-set-possibilities ed (format nil "methods for ~A" operation) (mapcar #'%method-possibility ms) :go go))))

(defun edit-combined-methods (ed operation thing &key (go t))
  "Make the methods that form the handler for OPERATION of the flavor or class THING (a symbol) the editor's possibilities, in
the order they run."
  (multiple-value-bind (kind name) (examinable-kind thing)
    (unless kind (error "~S is neither a flavor nor a class" thing))
    (let ((ms nil) (op nil))
      (if (eq kind :flavor)
          (progn
            (dolist (c (%operation-candidates operation))
              (when (and (keywordp c) (null ms))
                (setq ms (flavor-combined-methods name c) op c)))
            (when (null ms)
              (let ((gf (find-if (lambda (c) (and (not (keywordp c)) (%find-gf c))) (%operation-candidates operation))))
                (when gf (setq ms (class-combined-methods gf name) op gf)))))
          (let ((gf (find-if (lambda (c) (and (not (keywordp c)) (%find-gf c))) (%operation-candidates operation))))
            (when gf (setq ms (class-combined-methods gf name) op gf))))
      (if (null ms)
          (ed-message* ed "~A does not handle ~A" (%ex-string name) operation)
          (ed-set-possibilities ed (format nil "combined methods of ~A for ~A" (%ex-string op) (%ex-string name))
                                (mapcar #'%method-possibility ms) :go go)))))

(defun %read-operation-and-thing (ed prompt fn)
  (ed-read-string ed (format nil "~A (message or generic function): " prompt)
                  (lambda (op)
                    (if (string= op "")
                        (ed-message* ed "No operation given")
                        (let ((pkg (buffer-package-at (ed-buffer ed) (point-offset (ed-buffer ed)))))
                          (ed-read-string ed (format nil "~A ~A of flavor or class: " prompt op)
                                          (lambda (text)
                                            (let ((sym (let ((*ed-package* pkg)) (%find-symbol-named text))))
                                              (if sym
                                                  (handler-case (funcall fn op sym)
                                                    (error (e) (ed-message* ed "~A" e)))
                                                  (ed-message* ed "No symbol named ~A" text))))))))))

(defcmd edit-methods (ed arg)
  (ed-read-string ed "Edit methods for (message or generic function): "
                  (lambda (op) (if (string= op "") (ed-message* ed "No operation given") (edit-methods ed op)))))
(defcmd list-methods (ed arg)
  (ed-read-string ed "List methods for (message or generic function): "
                  (lambda (op) (if (string= op "") (ed-message* ed "No operation given") (edit-methods ed op :go nil)))))
(defcmd edit-combined-methods (ed arg)
  (%read-operation-and-thing ed "Edit combined methods for" (lambda (op thing) (edit-combined-methods ed op thing))))
(defcmd list-combined-methods (ed arg)
  (%read-operation-and-thing ed "List combined methods for" (lambda (op thing) (edit-combined-methods ed op thing :go nil))))

(defun %show-in-buffer (ed name text)
  (let ((b (ed-get-buffer ed name t)))
    (push-mark ed)
    (setf (buffer-read-only b) nil)
    (buffer-set-text b text)
    (setf (buffer-read-only b) t)
    (ed-switch-to-buffer ed b)
    (buf-goto b 0 0)
    b))

(defun %read-class-name (ed prompt fn)
  (ed-read-string ed (format nil "~A (flavor or class): " prompt)
                  (lambda (text)
                    (let* ((pkg (buffer-package-at (ed-buffer ed) (point-offset (ed-buffer ed))))
                           (sym (let ((*ed-package* pkg)) (%find-symbol-named text))))
                      (if sym
                          (handler-case (funcall fn sym) (error (e) (ed-message* ed "~A" e)))
                          (ed-message* ed "No symbol named ~A" text))))))

(defcmd show-documentation-flavor (ed arg)
  (%read-class-name ed "Show documentation of"
                    (lambda (sym) (%show-in-buffer ed "*Flavor*" (with-output-to-string (s) (examine-class sym :stream s))))))
(defcmd show-flavor-initializations (ed arg)
  (%read-class-name ed "Show initializations of"
                    (lambda (sym) (%show-in-buffer ed "*Flavor*" (with-output-to-string (s) (examine-initializations sym :detailed t :stream s))))))
