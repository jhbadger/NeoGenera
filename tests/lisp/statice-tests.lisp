;;;; statice-tests.lisp -- the Statice database: schemas, entities, transactions, queries, indexes, persistence and concurrency.
;;;; Everything is written with the public STATICE names, in package CL, with STT- prefixed types so nothing collides.

(in-package :cl)

;;; ---- helpers ------------------------------------------------------------------------------------------------------------------------

(defvar *stt-counter* 0)
(defvar *stt-dirs* nil)

(defun stt-new-fs ()
  "A fresh Statice file system on a new host directory; returns its name (a string)."
  (let* ((n (incf *stt-counter*))
         (stamp (format nil "~D~D" (mod (get-universal-time) 100000) (mod (get-internal-real-time) 1000003)))
         (dir (format nil "/tmp/nst~A~D~D/" stamp (random 1000) n))
         (name (format nil "stt~A~D" (mod (get-universal-time) 10000) n)))
    (setq *st-registry-path* (format nil "~Areg.lisp" dir))
    (setq *st-file-systems* nil)
    (statice:create-statice-file-system name :directory (format nil "~Afs" dir))
    (push dir *stt-dirs*)
    name))

(defun stt-path (fs &rest parts) (format nil "~A:>~{~A~^>~}" fs parts))

(defmacro stt-tx ((path) &body body)
  `(statice:with-database (stt-db ,path) (statice:with-transaction () ,@body)))

(defun stt-error-class (thunk)
  "The class name of the error THUNK signals, or :NONE."
  (handler-case (progn (funcall thunk) :none)
    (statice:function-uniqueness-violation () :function-uniqueness)
    (statice:index-uniqueness-violation () :index-uniqueness)
    (statice:entity-handle-deleted () :deleted)
    (statice:entity-handle-not-committed () :not-committed)
    (statice:entity-not-found-in-set () :not-in-set)
    (statice:value-not-a-set () :not-a-set)
    (statice:not-inside-transaction () :no-transaction)
    (statice:no-current-database () :no-database)
    (statice:wrong-type-entity () :wrong-type-entity)
    (statice:no-function-named () :no-function)
    (statice:no-entity-type-named () :no-type)
    (statice:function-error () :function-error)
    (error () :other)))

;;; ---- the bank ------------------------------------------------------------------------------------------------------------------------

(statice:define-schema stt-bank (stt-account))
(statice:define-entity-type stt-account ()
  ((name string :inverse stt-account-named :unique t :inverse-index t)
   (balance integer)))

(defvar *stt-bank* nil)

(defun stt-make-bank ()
  (let ((fs (stt-new-fs)))
    (setq *stt-bank* (stt-path fs "finance" "bank"))
    (statice:make-database *stt-bank* 'stt-bank)
    *stt-bank*))

(defun stt-open-account (name balance)
  (stt-tx (*stt-bank*) (make-stt-account :name name :balance balance)))
(defun stt-deposit (name amount)
  (stt-tx (*stt-bank*) (incf (stt-account-balance (stt-account-named name)) amount)))
(defun stt-transfer (from to amount)
  (stt-tx (*stt-bank*)
    (decf (stt-account-balance (stt-account-named from)) amount)
    (incf (stt-account-balance (stt-account-named to)) amount)
    (when (minusp (stt-account-balance (stt-account-named from))) (error "Insufficient funds in ~A's account" from))))
(defun stt-bank-total ()
  (stt-tx (*stt-bank*) (let ((n 0)) (statice:for-each ((a stt-account)) (incf n (stt-account-balance a))) n)))

(deftest statice-bank-example
  (stt-make-bank)
  (stt-open-account "George" 100)
  (stt-open-account "Fred" 50)
  (stt-deposit "george" 10)
  (is-equal 160 (stt-bank-total))
  (is (eq :other (stt-error-class (lambda () (stt-transfer "Fred" "George" 500)))))
  (is-equal 160 (stt-bank-total))
  (stt-transfer "George" "Fred" 30)
  (stt-tx (*stt-bank*)
    (is-equal 80 (stt-account-balance (stt-account-named "George")))
    (is-equal 80 (stt-account-balance (stt-account-named "FRED")))
    (is (null (stt-account-named "nobody")))
    (is-equal "George" (stt-account-name (stt-account-named "george")))))

(deftest statice-entity-handles
  (stt-make-bank)
  (let ((a (stt-open-account "A" 1)))
    (is (typep a 'stt-account))
    (is (typep a 'statice:entity-handle))
    (stt-tx (*stt-bank*)
      (is (eq a (stt-account-named "a")))
      (is (eq a (stt-account-named "A"))))
    (is (eq :no-transaction (stt-error-class (lambda () (stt-account-balance a)))))
    (is (eq :no-database (stt-error-class (lambda () (statice:with-transaction () (make-stt-account :name "x" :balance 1))))))))

;;; ---- persistence ---------------------------------------------------------------------------------------------------------------------

(deftest statice-persistence
  (stt-make-bank)
  (stt-open-account "George" 100)
  (stt-open-account "Fred" 50)
  (stt-transfer "George" "Fred" 25)
  (statice:terminate-database *stt-bank*)
  (is (not (gethash (nth-value 3 (st-parse-db-path *stt-bank*)) *st-open-databases*)))
  (is-equal 150 (stt-bank-total))
  (stt-tx (*stt-bank*)
    (is-equal 75 (stt-account-balance (stt-account-named "George")))
    (is-equal 75 (stt-account-balance (stt-account-named "Fred"))))
  ;; a checkpoint folds the log into the snapshot
  (statice:checkpoint-database *stt-bank*)
  (stt-deposit "George" 1)
  (statice:terminate-database *stt-bank*)
  (stt-tx (*stt-bank*) (is-equal 76 (stt-account-balance (stt-account-named "George")))))

(deftest statice-recovery-discards-torn-commit
  (stt-make-bank)
  (stt-open-account "George" 100)
  (stt-deposit "George" 5)
  (let ((db (gethash (nth-value 3 (st-parse-db-path *stt-bank*)) *st-open-databases*)))
    (statice:terminate-database *stt-bank*)
    ;; simulate a crash in the middle of writing the next commit record
    (with-open-file (s (stdb-log-file db) :direction :output :if-exists :append)
      (write-string "(:COMMIT 99 ((:REC 1 (:S \"STATICE-USER\" \"ACCOUNT\") ((" s)))
  (stt-tx (*stt-bank*) (is-equal 105 (stt-account-balance (stt-account-named "George"))))
  ;; and the database keeps working after recovery
  (stt-deposit "George" 1)
  (statice:terminate-database *stt-bank*)
  (stt-tx (*stt-bank*) (is-equal 106 (stt-account-balance (stt-account-named "George")))))

(deftest statice-aborted-transaction-leaves-no-trace
  (stt-make-bank)
  (stt-open-account "George" 100)
  (catch 'stt-out
    (stt-tx (*stt-bank*)
      (setf (stt-account-balance (stt-account-named "George")) 1)
      (make-stt-account :name "Ghost" :balance 5)
      (throw 'stt-out nil)))
  (statice:terminate-database *stt-bank*)
  (stt-tx (*stt-bank*)
    (is-equal 100 (stt-account-balance (stt-account-named "George")))
    (is (null (stt-account-named "Ghost")))))

(deftest statice-file-systems-and-pathnames
  (let* ((fs (stt-new-fs)) (p (stt-path fs "a" "b" "db")))
    (is-equal (list fs) (mapcar #'car (st-file-systems)))
    (statice:create-statice-directory (stt-path fs "a" "b" ""))
    (statice:make-database p 'stt-bank)
    (is-equal '("db") (statice:list-statice-directory (stt-path fs "a" "b" "")))
    (is-equal '("b>") (statice:list-statice-directory (stt-path fs "a" "")))
    (is (eq :other (stt-error-class (lambda () (statice:make-database p 'stt-bank)))))
    (statice:make-database p 'stt-bank :if-exists :create)
    (is (statice:delete-database p))
    (is (null (statice:open-database p t)))
    (is (eq :function-error (stt-error-class (lambda () (statice:open-database p)))))
    (is (eq :function-error (stt-error-class (lambda () (statice:open-database "nosuchfs:>x>y")))))))

;;; ---- the university schema ----------------------------------------------------------------------------------------------------------------

(statice:define-schema stt-university
  (stt-person stt-student stt-grad stt-shirt stt-course stt-instructor stt-department))
(statice:define-entity-type stt-person ()
  ((name string :unique t :no-nulls t :cached t :inverse stt-person-named :inverse-index t)
   (id-number integer :unique t :read-only t)))
(statice:define-entity-type stt-student (stt-person)
  ((dept stt-department :inverse stt-students-in-dept)
   (courses (statice:set-of stt-course) :index t :inverse stt-course-students)
   (shirts (statice:set-of stt-shirt) :unique t :inverse stt-shirt-owner)))
(statice:define-entity-type stt-grad (stt-student)
  ((thesis-advisor stt-instructor))
  (:conc-name stt-grad-))
(statice:define-entity-type stt-shirt ()
  ((size integer)
   (color string :initform "white")
   (washed boolean)))
(statice:define-entity-type stt-course ()
  ((title string :inverse stt-courses-entitled)
   (dept stt-department)
   (instructor stt-instructor))
  (:multiple-index (title dept) :unique t))
(statice:define-entity-type stt-instructor (stt-person)
  ((rank stt-rank :initform "Assistant")
   (dept stt-department :no-nulls t)
   (visiting boolean)
   (salary single-float))
  (:conc-name stt-instr-)
  (:multiple-index (rank salary)))
(statice:define-entity-type stt-department ()
  ((name string :unique t :inverse stt-department-named :inverse-index t)
   (head stt-instructor)))
(statice:define-statice-type stt-rank () :expander '(statice:member-sequence ("Assistant" "Associate" "Full")))

(defvar *stt-u* nil)
(defvar *stt-english* nil) (defvar *stt-physics* nil)

(defmacro stt-u (&body body) `(stt-tx (*stt-u*) ,@body))

(defun stt-make-university ()
  (let ((fs (stt-new-fs)))
    (setq *stt-u* (stt-path fs "univ" "u"))
    (statice:make-database *stt-u* 'stt-university)
    (stt-u
      (setq *stt-english* (make-stt-department :name "English"))
      (setq *stt-physics* (make-stt-department :name "Physics"))
      (let* ((einstein (make-stt-instructor :name "Einstein" :dept *stt-physics* :salary 90000.0))
             (smith (make-stt-instructor :name "Smith" :dept *stt-english* :rank "Full" :salary 55000.0))
             (jones (make-stt-instructor :name "Jones" :dept *stt-english* :salary 40000.0)))
        (declare (ignorable jones))
        (setf (stt-department-head *stt-physics*) einstein)
        (let* ((c1 (make-stt-course :title "Lit 101" :dept *stt-english* :instructor smith))
               (c2 (make-stt-course :title "Relativity" :dept *stt-physics* :instructor einstein))
               (c3 (make-stt-course :title "Lit 101" :dept *stt-physics* :instructor einstein))
               (joe (make-stt-student :name "Joe Cool" :dept *stt-english* :id-number 1 :courses (list c1 c2)))
               (ann (make-stt-grad :name "Ann" :dept *stt-physics* :thesis-advisor einstein)))
          (statice:add-to-set (stt-student-courses ann) c2)
          (statice:add-to-set (stt-student-courses ann) c3)
          (statice:add-to-set (stt-student-shirts joe) (make-stt-shirt :size 12))
          (make-stt-shirt :size 16 :color "blue") (make-stt-shirt :size 10 :color "Blue") (make-stt-shirt :size 20))))
    *stt-u*))

(deftest statice-university-basics
  (stt-make-university)
  (stt-u
    (let ((joe (stt-person-named "joe cool")) (ann (stt-person-named "ANN")))
      (is-equal '("Lit 101" "Relativity") (mapcar #'stt-course-title (stt-student-courses joe)))
      (is (eq (stt-department-named "english") (stt-student-dept joe)))
      (is (typep ann 'stt-student)) (is (typep ann 'stt-person)) (is (not (typep joe 'stt-grad)))
      (is (eq ann (stt-person-named "Ann")))
      (is-equal 1 (stt-person-id-number joe))
      (is (typep (stt-grad-thesis-advisor ann) 'stt-instructor))
      (is-equal "Einstein" (stt-person-name (stt-grad-thesis-advisor ann))))))

(deftest statice-null-values
  (stt-make-university)
  (stt-u
    (let ((ann (stt-person-named "Ann")) (smith (stt-person-named "Smith")))
      (is-equal '(nil nil) (multiple-value-list (stt-person-id-number ann)))
      (is-equal '(1 t) (multiple-value-list (stt-person-id-number (stt-person-named "Joe Cool"))))
      (is-equal '(nil nil) (multiple-value-list (stt-instr-visiting smith)))
      (setf (stt-instr-visiting smith) nil)
      (is-equal '(nil t) (multiple-value-list (stt-instr-visiting smith)))
      (statice:set-attribute-value-to-null smith 'visiting)
      (is-equal '(nil nil) (multiple-value-list (stt-instr-visiting smith)))
      (setf (stt-instr-visiting smith) t)
      (is-equal '(t t) (multiple-value-list (stt-instr-visiting smith)))
      (is (statice:attribute-value-null-p ann 'id-number))
      (is (not (statice:attribute-value-null-p (stt-person-named "Joe Cool") 'id-number))))))

(deftest statice-null-values-2
  (stt-make-university)
  (stt-u
    (let ((smith (stt-person-named "Smith")))
      (is-equal "Full" (stt-instr-rank smith))
      (setf (stt-instr-salary smith) nil)
      (is-equal '(nil nil) (multiple-value-list (stt-instr-salary smith)))
      (is (eq :function-error (stt-error-class (lambda () (setf (stt-person-name smith) nil)))))
      (is (eq :function-error (stt-error-class (lambda () (make-stt-instructor :name "NoDept")))))
      (is (eq :function-error (stt-error-class (lambda () (make-stt-person :id-number 5)))))
      (is (eq :function-error (stt-error-class (lambda () (setf (stt-instr-rank smith) "Emeritus"))))))))

(deftest statice-initforms
  (stt-make-university)
  (stt-u
    (is-equal "white" (stt-shirt-color (make-stt-shirt)))
    (is-equal "black" (stt-shirt-color (make-stt-shirt :color "black")))
    (is-equal '(nil nil) (multiple-value-list (stt-shirt-color (make-stt-shirt :color nil))))
    (is-equal "Assistant" (stt-instr-rank (make-stt-instructor :name "New" :dept *stt-english*)))))

(deftest statice-read-only
  (stt-make-university)
  (stt-u
    (is (eq :other (stt-error-class (lambda () (funcall (fdefinition '(setf stt-person-id-number)) 7 (stt-person-named "Joe Cool"))))))
    (is (eq :function-error (stt-error-class (lambda () (setf (statice:attribute-value (stt-person-named "Joe Cool") 'id-number) 7)))))
    (is (eq :not-a-set (stt-error-class (lambda () (statice:add-to-set* (stt-person-named "Joe Cool") 'id-number 7)))))))

;;; ---- uniqueness ----------------------------------------------------------------------------------------------------------------------

(deftest statice-uniqueness
  (stt-make-university)
  (is (eq :function-uniqueness (stt-error-class (lambda () (stt-u (make-stt-person :name "Ann"))))))
  (is (eq :function-uniqueness (stt-error-class (lambda () (stt-u (make-stt-instructor :name "Ann" :dept *stt-english*))))))
  (is (eq :function-uniqueness (stt-error-class (lambda () (stt-u (setf (stt-person-name (stt-person-named "Joe Cool")) "Smith"))))))
  ;; null never conflicts
  (stt-u (make-stt-student :name "N1") (make-stt-student :name "N2")))

(deftest statice-unique-null-ids
  (stt-make-university)
  (stt-u (make-stt-student :name "N1") (make-stt-student :name "N2"))
  (stt-u (let ((n 0)) (statice:for-each ((s stt-student) (:where (null (stt-person-id-number s)))) (incf n)) (is-equal 3 n))))

(deftest statice-multiple-index-uniqueness
  (stt-make-university)
  (is (eq :index-uniqueness (stt-error-class (lambda () (stt-u (make-stt-course :title "lit 101" :dept *stt-english*))))))
  (stt-u (make-stt-course :title "Lit 101" :dept nil) (make-stt-course :title "Lit 101" :dept nil))
  (stt-u (make-stt-course :title "Lit 102" :dept *stt-english*)))

(deftest statice-unique-set-attribute
  (stt-make-university)
  (stt-u
    (let ((joe (stt-person-named "Joe Cool")) (ann (stt-person-named "Ann")) (shirt (make-stt-shirt :size 9)))
      (statice:add-to-set (stt-student-shirts joe) shirt)
      (is (eq joe (stt-shirt-owner shirt)))
      (is (eq :function-uniqueness (stt-error-class (lambda () (statice:add-to-set (stt-student-shirts ann) shirt)))))
      (statice:delete-from-set (stt-student-shirts joe) shirt)
      (is (null (stt-shirt-owner shirt)))
      (statice:add-to-set (stt-student-shirts ann) shirt)
      (is (eq ann (stt-shirt-owner shirt))))))

;;; ---- sets -----------------------------------------------------------------------------------------------------------------------------

(deftest statice-sets
  (stt-make-university)
  (stt-u
    (let* ((joe (stt-person-named "Joe Cool")) (c3 (stt-course-for "Lit 101" "Physics")))
      (is-equal 2 (length (stt-student-courses joe)))
      (statice:add-to-set (stt-student-courses joe) c3)
      (is-equal 3 (length (stt-student-courses joe)))
      (statice:delete-from-set (stt-student-courses joe) c3)
      (is-equal 2 (length (stt-student-courses joe)))
      (is (eq :not-in-set (stt-error-class (lambda () (statice:delete-from-set (stt-student-courses joe) c3)))))
      (setf (stt-student-courses joe) (list c3))
      (is-equal (list c3) (stt-student-courses joe))
      (is (eq :not-a-set (stt-error-class (lambda () (setf (stt-student-courses joe) c3)))))
      (setf (stt-student-courses joe) nil)
      (is (null (stt-student-courses joe)))
      (is-equal '(nil t) (multiple-value-list (stt-student-courses joe))))))

(defun stt-course-for (title dept-name)
  (let (found)
    (statice:for-each ((c stt-course) (:where (and (string-equal (stt-course-title c) title)
                                                   (eq (stt-course-dept c) (stt-department-named dept-name)))))
      (setq found c))
    found))

(deftest statice-set-iteration-and-any
  (stt-make-university)
  (stt-u
    (let ((joe (stt-person-named "Joe Cool")) (names nil) (titles nil))
      (statice:for-each ((c (stt-student-courses joe))) (push (stt-course-title c) titles))
      (is-equal '("Relativity" "Lit 101") titles)
      (let ((rel (stt-course-for "Relativity" "Physics")))
        (statice:for-each ((s stt-student) (:where (eq rel (:any (stt-student-courses s))))) (push (stt-person-name s) names))
        (is-equal '("Joe Cool" "Ann") (sort names (lambda (a b) (string> a b))))
        (setq names nil)
        (statice:for-each ((s stt-student) (:where (and (eq rel (:any (stt-student-courses s)))
                                                        (eq (stt-student-dept s) *stt-english*))))
          (push (stt-person-name s) names))
        (is-equal '("Joe Cool") names)))))

(deftest statice-inverse-readers
  (stt-make-university)
  (stt-u
    (let ((joe (stt-person-named "Joe Cool")) (rel (stt-course-for "Relativity" "Physics")))
      (is-equal 2 (length (stt-course-students rel)))
      (is (member joe (stt-course-students rel)))
      (is-equal 1 (length (stt-students-in-dept *stt-english*)))
      (is-equal 2 (length (stt-courses-entitled "lit 101"))))))

(deftest statice-inverse-writers
  (stt-make-university)
  (stt-u
    (let ((joe (stt-person-named "Joe Cool")) (ann (stt-person-named "Ann")) (phys *stt-physics*))
      (setf (stt-students-in-dept phys) (list joe))
      (is (eq phys (stt-student-dept joe)))
      (is (eq nil (stt-student-dept ann)))
      (is-equal (list joe) (stt-students-in-dept phys))
      (setf (stt-students-in-dept phys) (list joe ann))
      (is-equal 2 (length (stt-students-in-dept phys))))))

;;; ---- inheritance and entity-typed attributes ----------------------------------------------------------------------------------------

(deftest statice-inheritance
  (stt-make-university)
  (stt-u
    (let ((people nil) (students nil) (grads nil))
      (statice:for-each ((p stt-person)) (push (stt-person-name p) people))
      (statice:for-each ((s stt-student)) (push (stt-person-name s) students))
      (statice:for-each ((g stt-grad)) (push (stt-person-name g) grads))
      (is-equal 5 (length people)) (is-equal '("Ann" "Joe Cool") (sort students #'string<)) (is-equal '("Ann") grads)
      (let ((n 0)) (statice:for-each ((s stt-student) (:where (typep s 'stt-grad))) (incf n)) (is-equal 1 n))
      (let ((joe (stt-person-named "Joe Cool")))
        (is (eq :wrong-type-entity (stt-error-class (lambda () (setf (stt-student-dept joe) joe)))))
        (is (eq :wrong-type-entity (stt-error-class (lambda () (make-stt-grad :name "X" :thesis-advisor joe)))))))))

;;; ---- deleting entities --------------------------------------------------------------------------------------------------------------

(deftest statice-delete-entity
  (stt-make-university)
  (let (c-rel)
    (stt-u
      (setq c-rel (stt-course-for "Relativity" "Physics"))
      (is-equal 2 (length (stt-course-students c-rel)))
      (statice:delete-entity c-rel)
      (is (eq :deleted (stt-error-class (lambda () (stt-course-title c-rel)))))
      (is-equal '("Lit 101") (mapcar #'stt-course-title (stt-student-courses (stt-person-named "Joe Cool")))))
    (stt-u
      (is (eq :deleted (stt-error-class (lambda () (stt-course-title c-rel)))))
      (let ((n 0)) (statice:for-each ((c stt-course)) (incf n)) (is-equal 2 n)))
    ;; a department that no-nulls attributes refer to cannot be deleted
    (is (eq :function-error (stt-error-class (lambda () (stt-u (statice:delete-entity *stt-english*))))))
    (stt-u (is (typep (stt-department-named "English") 'stt-department)))
    ;; single-valued references to a deleted entity become null
    (stt-u
      (let ((einstein (stt-person-named "Einstein")))
        (statice:delete-entity einstein)
        (is-equal '(nil nil) (multiple-value-list (stt-department-head *stt-physics*)))
        (is (null (stt-grad-thesis-advisor (stt-person-named "Ann"))))
        (is (null (stt-person-named "Einstein")))))))

(deftest statice-delete-clears-references
  (stt-make-university)
  (stt-u
    (let ((h (stt-department-head *stt-physics*)) (joe (stt-person-named "Joe Cool")))
      (is (typep h 'stt-instructor))
      (statice:delete-entity joe)
      (is (null (stt-course-students (stt-course-for "Lit 101" "English"))))
      (statice:delete-entity (stt-person-named "Ann"))
      (is (null (stt-course-students (stt-course-for "Relativity" "Physics")))))))

(deftest statice-uncommitted-handles
  (stt-make-university)
  (let (h)
    (catch 'stt-out
      (stt-u (setq h (make-stt-shirt :size 99)) (throw 'stt-out nil)))
    (stt-u (is (eq :not-committed (stt-error-class (lambda () (stt-shirt-size h))))))))

;;; ---- transactions --------------------------------------------------------------------------------------------------------------------

(deftest statice-nested-transactions
  (stt-make-bank)
  (stt-open-account "A" 10)
  (stt-tx (*stt-bank*)
    (statice:with-transaction () (incf (stt-account-balance (stt-account-named "A")) 5))
    (is-equal 15 (stt-account-balance (stt-account-named "A"))))
  (stt-tx (*stt-bank*) (is-equal 15 (stt-account-balance (stt-account-named "A"))))
  ;; leaving an inner transaction abnormally aborts everything
  (catch 'stt-out
    (stt-tx (*stt-bank*)
      (incf (stt-account-balance (stt-account-named "A")) 100)
      (statice:with-transaction () (throw 'stt-out nil))))
  (stt-tx (*stt-bank*) (is-equal 15 (stt-account-balance (stt-account-named "A")))))

(deftest statice-handled-error-does-not-abort
  (stt-make-bank)
  (stt-open-account "A" 10)
  (stt-tx (*stt-bank*)
    (incf (stt-account-balance (stt-account-named "A")) 5)
    (handler-case (error "oops") (error () nil)))
  (stt-tx (*stt-bank*) (is-equal 15 (stt-account-balance (stt-account-named "A")))))

(deftest statice-cached-attributes
  (stt-make-university)
  (let (joe)
    (stt-u (setq joe (stt-person-named "Joe Cool")) (stt-person-name joe))
    ;; outside a transaction a cached reader returns the snapshot
    (is-equal "Joe Cool" (stt-person-name joe))
    (stt-u (setf (stt-person-name joe) "Joseph"))
    (is-equal "Joseph" (stt-person-name joe))
    (stt-u (is-equal "Joseph" (stt-person-name joe)))
    ;; an uncached attribute needs a transaction
    (is (eq :no-transaction (stt-error-class (lambda () (stt-student-courses joe)))))))

(deftest statice-restart-testing
  (stt-make-bank)
  (stt-open-account "A" 10)
  (let ((runs 0) (statice:*restart-testing* t))
    (stt-tx (*stt-bank*)
      (incf runs)
      (incf (stt-account-balance (stt-account-named "A")) 1)
      (incf (stt-account-balance (stt-account-named "A")) 1))
    (is (> runs 3))
    (is-equal 12 (let ((statice:*restart-testing* nil)) (stt-tx (*stt-bank*) (stt-account-balance (stt-account-named "A")))))))

;;; ---- for-each queries -----------------------------------------------------------------------------------------------------------------

(defun stt-names (list) (sort (mapcar #'stt-person-name list) #'string<))

(deftest statice-for-each-where
  (stt-make-university)
  (stt-u
    (let (r)
      (statice:for-each ((i stt-instructor) (:where (> (stt-instr-salary i) 50000))) (push i r))
      (is-equal '("Einstein" "Smith") (stt-names r)) (setq r nil)
      (statice:for-each ((i stt-instructor) (:where (< 50000 (stt-instr-salary i)))) (push i r))
      (is-equal '("Einstein" "Smith") (stt-names r)) (setq r nil)
      (statice:for-each ((i stt-instructor) (:where (and (equal "Full" (stt-instr-rank i)) (string-greaterp (stt-person-name i) "A")))) (push i r))
      (is-equal '("Smith") (stt-names r)) (setq r nil)
      (statice:for-each ((i stt-instructor) (:where (and (> (stt-instr-salary i) 10000) (<= (stt-instr-salary i) 55000)))) (push i r))
      (is-equal '("Jones" "Smith") (stt-names r)) (setq r nil)
      (statice:for-each ((p stt-person) (:where (statice::string-prefix "jo" (stt-person-name p)))) (push p r))
      (is-equal '("Jones" "Joe Cool") (sort (mapcar #'stt-person-name r) #'string>)) (setq r nil)
      (statice:for-each ((p stt-person) (:where (statice::string-search "in" (stt-person-name p)))) (push p r))
      (is-equal '("Einstein") (stt-names r)) (setq r nil)
      (statice:for-each ((p stt-person) (:where (null (stt-person-id-number p)))) (push p r))
      (is-equal 4 (length r)))))

(deftest statice-for-each-count-return-order
  (stt-make-university)
  (stt-u
    (let ((n 0)) (statice:for-each ((p stt-person) (:count 2)) (incf n)) (is-equal 2 n))
    (is (typep (statice:for-each ((p stt-person)) (return p)) 'stt-person))
    (is (typep (statice:for-each ((p stt-person) (:count 1)) (return p)) 'stt-person))
    (let (r)
      (statice:for-each ((p stt-person) (:order-by (stt-person-name p) ascending)) (push (stt-person-name p) r))
      (is-equal '("Ann" "Einstein" "Joe Cool" "Jones" "Smith") (reverse r)) (setq r nil)
      (statice:for-each ((p stt-person) (:order-by (stt-person-name p) descending) (:count 2)) (push (stt-person-name p) r))
      (is-equal '("Smith" "Jones") (reverse r)) (setq r nil)
      (statice:for-each ((s stt-shirt) (:order-by (stt-shirt-color s) ascending (stt-shirt-size s) descending)) (push (list (stt-shirt-color s) (stt-shirt-size s)) r))
      (is-equal '(("blue" 16) ("Blue" 10) ("white" 20) ("white" 12)) (reverse r)))))

(deftest statice-for-each-many-variables
  (stt-make-university)
  (stt-u
    (let (r)
      (statice:for-each ((i stt-instructor) (d stt-department)
                         (:where (and (eq d (stt-instr-dept i)) (eq (stt-department-head d) (stt-person-named "Einstein")))))
        (push (stt-person-name i) r))
      (is-equal '("Einstein") r)
      (setq r nil)
      (statice:for-each ((s stt-student) (d stt-department) (:where (eq (stt-student-dept s) d))) (push (cons (stt-person-name s) (stt-department-name d)) r))
      (is-equal '(("Ann" . "Physics") ("Joe Cool" . "English")) (sort r (lambda (a b) (string< (car a) (car b)))))
      (let ((n 0)) (statice:for-each ((a stt-department) (b stt-department)) (incf n)) (is-equal 4 n)))))

(deftest statice-for-each-errors
  (stt-make-university)
  (stt-u
    (is (eq :no-type (stt-error-class (lambda () (statice:for-each ((x stt-nothing)) nil)))))
    (is (eq :function-error (stt-error-class (lambda () (statice:for-each ((i stt-instructor) (d stt-department) (:order-by (stt-department-name d) ascending)) nil)))))
    (is (eq :function-error (stt-error-class (lambda () (statice:for-each ((i stt-instructor) (:where (frobnicate (stt-instr-salary i) 3))) nil)))))))

(deftest statice-dynamic-queries
  (stt-make-university)
  (stt-u
    (let (r)
      (statice:for-each* (lambda (i) (push i r)) 'stt-instructor :where '((salary > 50000)))
      (is-equal '("Einstein" "Smith") (stt-names r)) (setq r nil)
      (statice:for-each* (lambda (i) (push i r)) 'stt-instructor :where '((rank equal "Full") (name string-greaterp "A")))
      (is-equal '("Smith") (stt-names r)) (setq r nil)
      (statice:for-each* (lambda (p) (push (stt-person-name p) r)) 'stt-person :order-by '(name descending) :count 2)
      (is-equal '("Smith" "Jones") (reverse r))
      (is-equal 2 (statice:count-entities* 'stt-instructor :where '((salary > 50000))))
      (is-equal 5 (statice:count-entities* 'stt-person))
      (is-equal 1 (statice:count-entities* 'stt-student :where '((nil typep stt-grad))))
      (is-equal 1 (statice:count-entities* 'stt-person :where '((name string-search "ein")))))))

(deftest statice-dynamic-accessors
  (stt-make-university)
  (stt-u
    (let ((joe (stt-person-named "Joe Cool")) (ann (stt-person-named "Ann")))
      (is-equal '(1 t) (multiple-value-list (statice:attribute-value joe 'id-number)))
      (is-equal '(1 t) (multiple-value-list (statice:attribute-value joe 'stt-person-id-number)))
      (is-equal "Joe Cool" (statice:attribute-value joe 'name))
      (is-equal '(nil nil) (multiple-value-list (statice:attribute-value ann 'id-number)))
      (setf (statice:attribute-value joe 'dept) *stt-physics*)
      (is (eq *stt-physics* (stt-student-dept joe)))
      (statice:set-attribute-value-to-null joe 'dept)
      (is-equal '(nil nil) (multiple-value-list (stt-student-dept joe)))
      (let ((s (statice:make-entity 'stt-shirt :size 5 :color "red")))
        (is-equal 5 (stt-shirt-size s)))
      (is (eq joe (statice:inverse-attribute-value 'stt-person 'name "Joe Cool")))
      (is (eq ann (statice:inverse-attribute-value 'stt-person 'stt-person-name "Ann")))
      (is (null (statice:inverse-attribute-value 'stt-person 'name "joe cool")))
      (is (eq joe (statice:inverse-attribute-value 'stt-person 'name "joe cool" :exact nil)))
      (let ((c (stt-course-for "Lit 101" "English")))
        (statice:add-to-set* ann 'courses c)
        (is (member c (stt-student-courses ann)))
        (statice:delete-from-set* ann 'stt-student-courses c)
        (is (not (member c (stt-student-courses ann))))))))

;;; ---- indexes ----------------------------------------------------------------------------------------------------------------------------

(statice:define-schema stt-pts (stt-pt))
(statice:define-entity-type stt-pt ()
  ((a integer) (b integer) (s string) (tags (statice:set-of integer))))

(defvar *stt-lcg* 12345)
(defun stt-rand (n) (setq *stt-lcg* (mod (+ (* *stt-lcg* 1103515245) 12345) 2147483648)) (mod (floor *stt-lcg* 65536) n))

(defvar *stt-pts* nil)
(defun stt-make-pts (count)
  (let ((fs (stt-new-fs)))
    (setq *stt-pts* (stt-path fs "p" "pts") *stt-lcg* 777)
    (statice:make-database *stt-pts* 'stt-pts)
    (stt-tx (*stt-pts*)
      (dotimes (i count)
        (make-stt-pt :a (stt-rand 20) :b (if (= 0 (stt-rand 7)) nil (stt-rand 5))
                     :s (let ((k (stt-rand 6))) (if (= k 5) nil (nth k '("alpha" "Alpha" "beta" "gamma" "Beta"))))
                     :tags (let (l) (dotimes (j (stt-rand 4)) (push (stt-rand 10) l)) l))))))

(defun stt-ids (list) (sort (mapcar #'st-handle-id list) #'<))

(defmacro stt-pt-query (where &rest clauses)
  `(let (r) (statice:for-each ((p stt-pt) (:where ,where) ,@clauses) (push p r)) (stt-ids r)))
(defmacro stt-pt-brute (test)
  `(let (r) (statice:for-each ((p stt-pt)) (when ,test (push p r))) (stt-ids r)))

(deftest statice-indexes-do-not-change-results
  (stt-make-pts 120)
  (let ((queries
          (list (cons (lambda () (stt-pt-query (= (stt-pt-a p) 7))) (lambda () (stt-pt-brute (eql (stt-pt-a p) 7))))
                (cons (lambda () (stt-pt-query (> (stt-pt-a p) 14))) (lambda () (stt-pt-brute (and (stt-pt-a p) (> (stt-pt-a p) 14)))))
                (cons (lambda () (stt-pt-query (and (>= (stt-pt-a p) 3) (< (stt-pt-a p) 6))))
                      (lambda () (stt-pt-brute (<= 3 (stt-pt-a p) 5))))
                (cons (lambda () (stt-pt-query (and (= (stt-pt-a p) 4) (= (stt-pt-b p) 2))))
                      (lambda () (stt-pt-brute (and (eql (stt-pt-a p) 4) (eql (stt-pt-b p) 2)))))
                (cons (lambda () (stt-pt-query (and (= (stt-pt-a p) 4) (> (stt-pt-b p) 1))))
                      (lambda () (stt-pt-brute (and (eql (stt-pt-a p) 4) (stt-pt-b p) (> (stt-pt-b p) 1)))))
                (cons (lambda () (stt-pt-query (string-equal (stt-pt-s p) "ALPHA")))
                      (lambda () (stt-pt-brute (let ((s (stt-pt-s p))) (and s (string-equal s "alpha"))))))
                (cons (lambda () (stt-pt-query (string= (stt-pt-s p) "Alpha")))
                      (lambda () (stt-pt-brute (equal (stt-pt-s p) "Alpha"))))
                (cons (lambda () (stt-pt-query (statice::string-prefix "al" (stt-pt-s p))))
                      (lambda () (stt-pt-brute (let ((s (stt-pt-s p))) (and s (>= (length s) 2) (string-equal "al" (subseq s 0 2)))))))
                (cons (lambda () (stt-pt-query (eql 3 (:any (stt-pt-tags p)))))
                      (lambda () (stt-pt-brute (member 3 (stt-pt-tags p))))))))
    (flet ((check (label)
             (stt-tx (*stt-pts*)
               (let ((i 0))
                 (dolist (q queries)
                   (incf i)
                   (let ((got (funcall (car q))) (want (funcall (cdr q))))
                     (is-equal want got)
                     (unless (equal want got) (format t "  query ~D differs ~A: ~S vs ~S~%" i label want got))))))))
      (check "no index")
      (stt-tx (*stt-pts*)
        (statice:make-inverse-index 'stt-pt-a)
        (statice:make-inverse-index 'stt-pt-s)
        (statice:make-inverse-index 'stt-pt-tags))
      (check "inverse indexes")
      (stt-tx (*stt-pts*)
        (statice:make-inverse-index 'stt-pt-s :exact t)
        (statice:make-multiple-index '(stt-pt-a stt-pt-b)))
      (check "plus exact and multiple")
      ;; changes keep the indexes right
      (stt-tx (*stt-pts*)
        (let ((n 0))
          (statice:for-each ((p stt-pt) (:where (= (stt-pt-a p) 7)))
            (setf (stt-pt-a p) 8) (incf n))
          (statice:for-each ((p stt-pt) (:where (< (stt-pt-a p) 2))) (statice:delete-entity p))
          (make-stt-pt :a 7 :b 2 :s "alpha")))
      (check "after updates")
      (statice:terminate-database *stt-pts*)
      (check "after reopening")
      (stt-tx (*stt-pts*)
        (statice:delete-inverse-index 'stt-pt-a)
        (statice:delete-multiple-index '(stt-pt-a stt-pt-b)))
      (check "after deleting indexes"))))

(defun stt-plan-access () (getf (first statice:*last-query-plan*) :access))

(deftest statice-query-plans
  (stt-make-pts 60)
  (stt-tx (*stt-pts*)
    (stt-pt-query (= (stt-pt-a p) 7))
    (is-equal '((:extent stt-pt)) (stt-plan-access)))
  (stt-tx (*stt-pts*) (statice:make-inverse-index 'stt-pt-a) (statice:make-inverse-index 'stt-pt-b))
  (stt-tx (*stt-pts*)
    (stt-pt-query (> (stt-pt-a p) 7))
    (is (eq :inverse-index (first (first (stt-plan-access)))))
    (stt-pt-query (and (> (stt-pt-a p) 7) (< (stt-pt-b p) 3)))
    (is-equal 2 (length (stt-plan-access)))
    (stt-pt-query (> (stt-pt-a p) 7) (:order-by (stt-pt-a p) descending))
    (is (member :sort (flatten-plan statice:*last-query-plan*))))
  (stt-tx (*stt-pts*) (statice:make-multiple-index '(stt-pt-a stt-pt-b)))
  (stt-tx (*stt-pts*)
    (stt-pt-query (and (= (stt-pt-a p) 7) (= (stt-pt-b p) 2)))
    (is (eq :multiple-index (first (first (stt-plan-access)))))
    (is-equal 1 (length (stt-plan-access))))
  (is (stt-tx (*stt-pts*) (statice:multiple-index-exists '(stt-pt-a stt-pt-b))))
  (is (stt-tx (*stt-pts*) (statice:inverse-index-exists 'stt-pt-a)))
  (is (not (stt-tx (*stt-pts*) (statice:inverse-index-exists 'stt-pt-s))))
  (is (not (stt-tx (*stt-pts*) (statice:index-exists 'stt-pt-tags)))))

(deftest statice-order-by-index
  (stt-make-pts 80)
  (stt-tx (*stt-pts*) (statice:make-inverse-index 'stt-pt-a))
  (stt-tx (*stt-pts*)
    (let (r) (statice:for-each ((p stt-pt) (:order-by (stt-pt-a p) ascending)) (push (stt-pt-a p) r))
      (is-equal (sort (copy-list r) #'>) r)
      (is (member :order-index (flatten-plan statice:*last-query-plan*))))
    (let (r) (statice:for-each ((p stt-pt) (:order-by (stt-pt-a p) descending)) (push (stt-pt-a p) r))
      (is-equal (sort (copy-list r) #'<) r))))

(defun flatten-plan (x) (cond ((null x) nil) ((atom x) (list x)) (t (append (flatten-plan (car x)) (flatten-plan (cdr x))))))

(deftest statice-multiple-index-order
  (stt-make-pts 80)
  (stt-tx (*stt-pts*) (statice:make-multiple-index '(stt-pt-a stt-pt-b)))
  (stt-tx (*stt-pts*)
    ;; b has nulls, so the multiple index does not hold every entity: the planner must still return all of them in order
    (let (r)
      (statice:for-each ((p stt-pt) (:order-by (stt-pt-a p) ascending (stt-pt-b p) ascending)) (push (cons (stt-pt-a p) (stt-pt-b p)) r))
      (setq r (nreverse r))
      (is-equal 80 (length r))
      (is-equal r (stable-sort (copy-list r) (lambda (x y) (or (< (car x) (car y))
                                                                (and (= (car x) (car y))
                                                                     (cond ((null (cdr x)) (cdr y)) ((null (cdr y)) nil) (t (< (cdr x) (cdr y))))))))))))

;;; ---- strings: regular and exact comparison -------------------------------------------------------------------------------------------

(statice:define-schema stt-names (stt-nm))
(statice:define-entity-type stt-nm ()
  ((s string :inverse stt-nm-named :inverse-exact stt-nm-exactly :inverse-index t :inverse-index-exact t)
   (n integer)))

(deftest statice-regular-and-exact-comparison
  (let* ((fs (stt-new-fs)) (p (stt-path fs "n" "names")))
    (statice:make-database p 'stt-names)
    (stt-tx (p) (make-stt-nm :s "Joe" :n 1) (make-stt-nm :s "joe" :n 2) (make-stt-nm :s "Zed" :n 3))
    (stt-tx (p)
      (is-equal '(1 2) (sort (mapcar #'stt-nm-n (stt-nm-named "JOE")) #'<))
      (is-equal '(1) (mapcar #'stt-nm-n (stt-nm-exactly "Joe")))
      (is-equal '(2) (mapcar #'stt-nm-n (stt-nm-exactly "joe")))
      (is (null (stt-nm-exactly "JOE")))
      (is (null (stt-nm-named "nobody")))
      (is-equal '(3) (mapcar #'stt-nm-n (stt-nm-named "zed")))
      (is-equal 2 (statice:count-entities* 'stt-nm :where '((s string-equal "joe"))))
      (is-equal 1 (statice:count-entities* 'stt-nm :where '((s string= "joe"))))
      (is-equal 3 (statice:count-entities* 'stt-nm :where '((s string> "A"))))
      (is-equal 1 (statice:count-entities* 'stt-nm :where '((s string> "a"))))
      (is (statice:inverse-index-exists 'stt-nm-s :exact t))
      (is (statice:inverse-index-exists 'stt-nm-s)))))

;;; ---- value types -----------------------------------------------------------------------------------------------------------------------

(statice:define-schema stt-types (stt-thing))
(statice:define-entity-type stt-thing ()
  ((int integer) (small (integer 0 100)) (flag boolean) (dbl double-float) (sgl single-float) (num number)
   (str string) (lim (statice:limited-string 5)) (sym symbol) (ch character)
   (kind (member :a :b :c)) (blob t) (vec (vector (unsigned-byte 8))) (rank stt-rank) (entity statice:entity-handle)
   (any statice:all-but-entity) (when time:universal-time) (colour (statice:alist-member :alist (("red" . 1) ("blue" . 2))))))

(defun stt-make-types ()
  (let ((fs (stt-new-fs)))
    (statice:make-database (stt-path fs "t" "types") 'stt-types)
    (stt-path fs "t" "types")))

(deftest statice-value-types
  (let ((p (stt-make-types)))
    (stt-tx (p)
      (let ((x (make-stt-thing :int (expt 10 30) :small 42 :flag nil :dbl 1.5d0 :num 22/7 :str "hello" :lim "abc" :sym 'foo
                               :ch #\x :kind :b :blob (list 1 "two" 'three #\4 (vector 5 6)) :vec (vector 1 2 255)
                               :rank "Full" :when 3000000000 :colour 2)))
        (is-equal (expt 10 30) (stt-thing-int x)) (is-equal 42 (stt-thing-small x))
        (is-equal '(nil t) (multiple-value-list (stt-thing-flag x)))
        (is-equal 1.5d0 (stt-thing-dbl x)) (is-equal 22/7 (stt-thing-num x))
        (is-equal "hello" (stt-thing-str x)) (is-equal "abc" (stt-thing-lim x)) (is (eq 'foo (stt-thing-sym x)))
        (is (eql #\x (stt-thing-ch x))) (is (eq :b (stt-thing-kind x)))
        (is (equalp (list 1 "two" 'three #\4 (vector 5 6)) (stt-thing-blob x)))
        (is (equalp (vector 1 2 255) (stt-thing-vec x))) (is-equal "Full" (stt-thing-rank x))
        (is-equal 3000000000 (stt-thing-when x)) (is-equal 2 (stt-thing-colour x))
        (is-equal '(nil nil) (multiple-value-list (stt-thing-sgl x)))
        (is-equal 3 (length (stt-thing-vec x)))))
    (stt-tx (p)
      (let ((x (make-stt-thing)))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-int x) "no")))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-small x) 101)))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-small x) -1)))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-lim x) "toolong")))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-kind x) :d)))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-vec x) (vector 256))))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-rank x) "Emeritus")))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-ch x) "a")))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-flag x) 5)))))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-thing-any x) (make-stt-thing))))))
        (setf (stt-thing-flag x) t)
        (is-equal '(t t) (multiple-value-list (stt-thing-flag x)))))
    (statice:terminate-database p)
    (stt-tx (p)
      (let (r) (statice:for-each ((x stt-thing) (:where (eql 42 (stt-thing-small x)))) (setq r x))
        (is-equal (expt 10 30) (stt-thing-int r))
        (is (eq 'foo (stt-thing-sym r)))
        (is (equalp (list 1 "two" 'three #\4 (vector 5 6)) (stt-thing-blob r)))))))

(deftest statice-entities-in-untyped-attributes
  (let ((p (stt-make-types)))
    (stt-tx (p)
      (let* ((a (make-stt-thing :int 1)) (b (make-stt-thing :int 2 :entity a)) (c (make-stt-thing :int 3 :blob (list a "x" a))))
        (is (eq a (stt-thing-entity b)))
        (is-equal (list a "x" a) (stt-thing-blob c))
        (statice:delete-entity a)
        (is-equal '(nil nil) (multiple-value-list (stt-thing-entity b)))))
    (statice:terminate-database p)
    (stt-tx (p)
      (let (b) (statice:for-each ((x stt-thing) (:where (= (stt-thing-int x) 2))) (setq b x))
        (is-equal '(nil nil) (multiple-value-list (stt-thing-entity b)))))))

;;; logical value types
(statice:define-statice-type stt-even-int () :abbreviation-for '(and integer (satisfies evenp)))
(statice-type:define-value-type stt-celsius (:format :logical) (:based-on integer)
  (:encode (lambda (v spec) (declare (ignore spec)) (round (* v 10))))
  (:decode (lambda (v spec) (declare (ignore spec)) (/ v 10)))
  (:check (lambda (v spec) (declare (ignore spec)) (rationalp v))))
(statice:define-schema stt-logical (stt-lg))
(statice:define-entity-type stt-lg ()
  ((even stt-even-int) (temp stt-celsius :inverse stt-lg-at-temp :inverse-index t)))

(deftest statice-defined-types
  (let* ((fs (stt-new-fs)) (p (stt-path fs "l" "lg")))
    (statice:make-database p 'stt-logical)
    (stt-tx (p)
      (let ((x (make-stt-lg :even 4 :temp 215/10)))
        (is-equal 4 (stt-lg-even x)) (is-equal 43/2 (stt-lg-temp x))
        (is (eq :function-error (stt-error-class (lambda () (setf (stt-lg-even x) 3)))))
        (is (member x (stt-lg-at-temp 43/2)))))
    (statice:terminate-database p)
    (stt-tx (p) (let (r) (statice:for-each ((x stt-lg) (:where (> (stt-lg-temp x) 20))) (setq r x)) (is-equal 43/2 (stt-lg-temp r))))))

;;; ---- examining schemas ------------------------------------------------------------------------------------------------------------------

(deftest statice-schema-examination
  (let ((u (statice:get-template-schema 'stt-university)))
    (is-equal 'stt-university (statice:schema-name u))
    (is-equal 7 (length (statice:schema-types u)))
    (let* ((s (statice:get-template-entity-type 'stt-student)) (attrs (statice:type-attributes s))
           (shirts (find 'shirts attrs :key #'statice:attribute-name)) (courses (find 'courses attrs :key #'statice:attribute-name)))
      (is-equal 'stt-student (statice:type-name s))
      (is-equal '(stt-person) (statice:type-parent-names s))
      (is-equal '(dept courses shirts) (mapcar #'statice:attribute-name attrs))
      (is-equal 'stt-student-shirts (statice:attribute-function-name shirts))
      (is-equal 'stt-shirt-owner (statice:attribute-inverse-function-name shirts))
      (is (statice:attribute-value-is-set shirts))
      (is (statice:attribute-unique shirts))
      (is (not (statice:attribute-no-nulls shirts)))
      (is (statice:attribute-index-exists courses))
      (is (not (statice:attribute-inverse-index-exists courses)))
      (is (eq s (statice:attribute-type shirts)))
      (is (eq (statice:get-template-entity-type 'stt-shirt) (statice:attribute-value-type shirts)))
      (is (not (statice:attribute-read-only shirts))))
    (let* ((c (statice:get-template-entity-type 'stt-course)) (m (first (statice:type-multiple-indexes c))))
      (is-equal '(title dept) (statice:multiple-index-attribute-names m))
      (is (statice:multiple-index-unique m))
      (is (not (statice:multiple-index-case-sensitive m))))
    (let* ((p (statice:get-template-entity-type 'stt-person)) (name (first (statice:type-attributes p))))
      (is (statice:attribute-no-nulls name)) (is (statice:attribute-inverse-index-exists name))
      (is (statice:attribute-read-only (second (statice:type-attributes p))))))
  (stt-make-university)
  (is-equal 'stt-university (statice:get-real-schema-name *stt-u*))
  (let ((r (statice:get-real-schema *stt-u*)))
    (is-equal 7 (length (statice:schema-types r)))
    (is (not (eq r (statice:get-template-schema 'stt-university))))))

;;; ---- changing real schemas ------------------------------------------------------------------------------------------------------------

(statice:define-schema stt-evolve (stt-ev))
(statice:define-entity-type stt-ev () ((a integer) (c string)))

(defmacro stt-quietly (&body body) `(let ((*standard-output* (make-string-output-stream))) ,@body))

(deftest statice-update-database-schema
  (let* ((fs (stt-new-fs)) (p (stt-path fs "e" "ev")))
    (statice:make-database p 'stt-evolve)
    (stt-tx (p) (make-stt-ev :a 1 :c "one") (make-stt-ev :a 2 :c "two"))
    (is (null (stt-quietly (statice:update-database-schema p :confirm nil))))
    ;; add an attribute with an inverse index to the template, then update the real schema
    (statice:define-entity-type stt-ev () ((a integer) (b string :inverse stt-ev-with-b :inverse-index t) (c string)))
    (is-equal '("Add attribute B of entity type STT-EV")
              (mapcar (lambda (s) (string-trim " " (subseq s 0 (or (search "  (" s) (length s)))))
                      (stt-quietly (statice:update-database-schema p :confirm nil))))
    (stt-tx (p)
      (let (r) (statice:for-each ((e stt-ev)) (push (multiple-value-list (stt-ev-b e)) r)) (is-equal '((nil nil) (nil nil)) r))
      (statice:for-each ((e stt-ev) (:where (= (stt-ev-a e) 2))) (setf (stt-ev-b e) "bee"))
      (is-equal 2 (stt-ev-a (first (stt-ev-with-b "BEE")))))
    (statice:terminate-database p)
    (stt-tx (p) (is-equal 2 (stt-ev-a (first (stt-ev-with-b "bee")))))
    ;; an incompatible change loses the data of that attribute
    (statice:define-entity-type stt-ev () ((a integer) (b integer) (c string)))
    (let ((steps (stt-quietly (statice:update-database-schema p :confirm (lambda (descs) (declare (ignore descs)) t)))))
      (is (search "INCOMPATIBLE" (first steps))))
    (stt-tx (p) (statice:for-each ((e stt-ev)) (is-equal '(nil nil) (multiple-value-list (stt-ev-b e)))) 
      (is-equal 2 (statice:count-entities* 'stt-ev)))
    ;; declining leaves things alone
    (statice:define-entity-type stt-ev () ((a integer) (c string)))
    (is (null (stt-quietly (statice:update-database-schema p :confirm (lambda (descs) (declare (ignore descs)) nil)))))
    (is (eq :none (stt-error-class (lambda () (stt-tx (p) (stt-ev-b (first (let (r) (statice:for-each ((e stt-ev)) (push e r)) r))))))))))

(deftest statice-schema-name-and-removed-types
  (let* ((fs (stt-new-fs)) (p (stt-path fs "e" "ev2")))
    (statice:make-database p 'stt-evolve)
    (stt-tx (p) (make-stt-ev :a 1))
    (statice:define-schema stt-evolve-renamed (stt-ev))
    (statice:set-database-schema-name p 'stt-evolve-renamed)
    (statice:terminate-database p)
    (is-equal 'stt-evolve-renamed (statice:get-real-schema-name p))
    (is (eq :function-error (stt-error-class (lambda () (statice:set-database-schema-name p 'stt-no-such-schema)))))
    (stt-tx (p) (is-equal 1 (statice:count-entities* 'stt-ev)))))

(deftest statice-schema-not-loaded
  (let* ((fs (stt-new-fs)) (p (stt-path fs "e" "ev3")))
    (statice:make-database p 'stt-evolve)
    (statice:terminate-database p)
    (let ((saved (gethash 'stt-evolve *st-template-schemas*)))
      (remhash 'stt-evolve *st-template-schemas*)
      (unwind-protect (is (eq :function-error (stt-error-class (lambda () (statice:open-database p)))))
        (setf (gethash 'stt-evolve *st-template-schemas*) saved)))
    (is (typep (statice:open-database p) 'stdb))))

;;; ---- dump, load, copy, rename ----------------------------------------------------------------------------------------------------------

(deftest statice-dump-and-load
  (stt-make-university)
  (let* ((fs (nth-value 0 (st-parse-db-path *stt-u*))) (file (format nil "/tmp/nst-dump~D~D.txt" (mod (get-universal-time) 100000) (random 10000)))
         (p2 (stt-path fs "univ" "copy")))
    (is (> (statice:dump-database *stt-u* file) 10))
    (statice:load-database file p2)
    (statice:terminate-database p2)
    (stt-tx (p2)
      (is-equal 5 (statice:count-entities* 'stt-person))
      (is-equal 3 (statice:count-entities* 'stt-course))
      (let ((joe (stt-person-named "Joe Cool")))
        (is-equal 2 (length (stt-student-courses joe)))
        (is (typep (stt-student-dept joe) 'stt-department))
        (is-equal "English" (stt-department-name (stt-student-dept joe))))
      (is (eq :function-uniqueness (stt-error-class (lambda () (make-stt-person :name "Ann"))))))
    (delete-file file)))

(deftest statice-copy-rename-delete
  (stt-make-bank)
  (stt-open-account "George" 100)
  (let* ((fs (nth-value 0 (st-parse-db-path *stt-bank*))) (copy (stt-path fs "finance" "bank2")) (moved (stt-path fs "finance" "bank3")))
    (statice:copy-database *stt-bank* copy)
    ;; a copy has the same unique ID, so it cannot be open together with the original
    (is (eq :function-error (stt-error-class (lambda () (statice:open-database copy)))))
    (statice:terminate-database *stt-bank*)
    (stt-tx (copy) (is-equal 100 (stt-account-balance (stt-account-named "George"))))
    (statice:terminate-database copy)
    (statice:rename-database copy moved)
    (is (null (statice:open-database copy t)))
    (stt-tx (moved) (is-equal 100 (stt-account-balance (stt-account-named "George"))))
    (is (statice:delete-database moved))
    (is (not (statice:delete-database moved)))))

(deftest statice-view-and-show
  (stt-make-university)
  (let ((text (with-output-to-string (s)
                (let (joe) (stt-u (setq joe (stt-person-named "Joe Cool")))
                  (statice:view-entity s *stt-u* joe)))))
    (is (search "STT-STUDENT" text)) (is (search "Joe Cool" text)) (is (search "COURSES" text)))
  (let ((text (with-output-to-string (s) (st-show-schema *stt-u* s))))
    (is (search "Entity type STT-STUDENT" text)) (is (search "multiple index (TITLE DEPT) unique" text))))

;;; ---- concurrency ----------------------------------------------------------------------------------------------------------------------

(defun stt-spawn (name fn)
  "Run FN in a new process; returns a cons whose car becomes :DONE or (:ERROR condition)."
  (let* ((result (list nil))
         (p (process-run-function name (lambda ()
                                         (handler-case (progn (funcall fn) (setf (car result) :done))
                                           (error (e) (setf (car result) (list :error e))))))))
    (cons p result)))

(defvar *stt-join-seconds* 20 "A concurrency test that takes longer than this has hung: it fails instead of waiting forever.")

(defun stt-deadline () (+ (get-internal-real-time) (* *stt-join-seconds* internal-time-units-per-second)))

(defun stt-wait (whostate pred)
  "Wait for PRED, at most *STT-JOIN-SECONDS*; true if PRED became true."
  (let ((limit (stt-deadline)))
    (process-wait whostate (lambda () (or (funcall pred) (> (get-internal-real-time) limit))))
    (and (funcall pred) t)))

(defun stt-join (spawned)
  "The outcome of a spawned process, or :TIMEOUT (the process is killed) if it has not finished in time."
  (let ((p (car spawned)))
    (if (stt-wait "stt join" (lambda () (not (process-active-p p))))
        (cadr spawned)
        (progn (ignore-errors (process-kill p)) :timeout))))

(deftest statice-concurrent-deposits
  (stt-make-bank)
  (stt-open-account "Shared" 0)
  (let* ((attempts 0)
         (procs (loop for i from 1 to 3
                      collect (stt-spawn (format nil "depositor ~D" i)
                                         (lambda ()
                                           (dotimes (k 12)
                                             (stt-tx (*stt-bank*)
                                               (incf attempts)
                                               (incf (stt-account-balance (stt-account-named "Shared")) 1))))))))
    (dolist (p procs) (is-equal :done (stt-join p)))
    (stt-tx (*stt-bank*) (is-equal 36 (stt-account-balance (stt-account-named "Shared"))))
    (is (>= attempts 36))))

(deftest statice-deadlock-is-resolved
  (stt-make-bank)
  (stt-open-account "A" 0) (stt-open-account "B" 0)
  (let* ((arrived 0) (runs-1 0) (runs-2 0)
         (p1 (stt-spawn "p1" (lambda ()
                               (stt-tx (*stt-bank*)
                                 (incf runs-1)
                                 (incf (stt-account-balance (stt-account-named "A")) 1)
                                 (when (= runs-1 1) (incf arrived) (stt-wait "peer" (lambda () (>= arrived 2))))
                                 (incf (stt-account-balance (stt-account-named "B")) 1)))))
         (p2 (stt-spawn "p2" (lambda ()
                               (stt-tx (*stt-bank*)
                                 (incf runs-2)
                                 (incf (stt-account-balance (stt-account-named "B")) 10)
                                 (when (= runs-2 1) (incf arrived) (stt-wait "peer" (lambda () (>= arrived 2))))
                                 (incf (stt-account-balance (stt-account-named "A")) 10))))))
    (is-equal :done (stt-join p1)) (is-equal :done (stt-join p2))
    ;; one of them was the deadlock victim and ran its body again
    (is (> (+ runs-1 runs-2) 2))
    (stt-tx (*stt-bank*)
      (is-equal 11 (stt-account-balance (stt-account-named "A")))
      (is-equal 11 (stt-account-balance (stt-account-named "B"))))))

(deftest statice-isolation-readers-see-consistent-totals
  (stt-make-bank)
  (stt-open-account "X" 500) (stt-open-account "Y" 500)
  (let* ((stop nil)
         (writer (stt-spawn "mover" (lambda ()
                                      (dotimes (k 25) (stt-transfer "X" "Y" 7) (stt-transfer "Y" "X" 3))
                                      (setq stop t))))
         (bad 0) (reads 0))
    (loop (when stop (return))
          (let ((total (stt-bank-total))) (incf reads) (unless (= total 1000) (incf bad)))
          (when (> reads 2000) (return)))
    (is-equal :done (stt-join writer))
    (is-equal 0 bad)
    (is (> reads 0))
    (is-equal 1000 (stt-bank-total))))

(deftest statice-readers-share-locks
  (stt-make-bank)
  (stt-open-account "R" 5)
  (let* ((inside 0) (peak 0)
         (procs (loop for i from 1 to 3
                      collect (stt-spawn (format nil "reader ~D" i)
                                         (lambda ()
                                           (stt-tx (*stt-bank*)
                                             (stt-account-balance (stt-account-named "R"))
                                             (incf inside) (setq peak (max peak inside))
                                             (let ((until (+ (get-internal-real-time) (floor internal-time-units-per-second 20))))
                                               (process-wait "overlap" (lambda () (or (>= peak 3) (> (get-internal-real-time) until)))))
                                             (decf inside)))))))
    (dolist (p procs) (is-equal :done (stt-join p)))
    (is (>= peak 2))))

(deftest statice-writer-blocks-readers
  (stt-make-bank)
  (stt-open-account "W" 5)
  (let* ((log nil) (go-on nil)
         (writer (stt-spawn "writer" (lambda ()
                                       (stt-tx (*stt-bank*)
                                         (setf (stt-account-balance (stt-account-named "W")) 99)
                                         (push :written log)
                                         (stt-wait "go" (lambda () go-on))
                                         (push :committing log)))))
         (reader nil))
    (stt-wait "written" (lambda () (member :written log)))
    (setq reader (stt-spawn "reader" (lambda () (stt-tx (*stt-bank*) (push (stt-account-balance (stt-account-named "W")) log)))))
    (sleep 0.05)
    (is (not (member 99 log)))      ; the reader is waiting for the writer's lock
    (setq go-on t)
    (is-equal :done (stt-join writer)) (is-equal :done (stt-join reader))
    (is-equal 99 (car log))))

;;; ---- retries, restart testing modes, maintenance ---------------------------------------------------------------------------------------

(deftest statice-automatic-retry-control
  (stt-make-bank)
  (stt-open-account "A" 1)
  ;; with no automatic retry the abort condition is signalled in the context of WITH-TRANSACTION
  (let ((statice:*restart-testing* t) (caught nil))
    (handler-case (statice:with-database (db *stt-bank*) (statice:with-transaction (:automatic-retry nil) (stt-account-named "A")))
      (dbfs:restartable-transaction-abort (c) (setq caught c)))
    (is (typep caught 'dbfs:restartable-transaction-abort)))
  ;; a transaction that always aborts gives up after DBFS:*TRANSACTION-RETRY-LIMIT* restarts
  (let ((dbfs:*transaction-retry-limit* 3) (runs 0))
    (is (eq :limit (handler-case (statice:with-database (db *stt-bank*)
                                   (statice:with-transaction () (incf runs) (st-throw-abort "TRANSACTION-CONFLICT" "never works")))
                     (dbfs:transaction-retry-limit-exceeded () :limit))))
    (is-equal 4 runs)))

(deftest statice-restart-testing-modes
  (stt-make-bank)
  (dotimes (i 3) (stt-open-account (format nil "acct~D" i) i))
  (flet ((runs (mode)
           (let ((n 0) (statice:*restart-testing* mode))
             (stt-tx (*stt-bank*)
               (incf n)
               (statice:for-each ((a stt-account)) (stt-account-balance a)))
             n)))
    (let ((all (runs :all)) (some (runs :some)) (other (runs t)) (none (runs nil)))
      (is-equal 1 none)
      (is (> all some)) (is (> some other)) (is (> other none)))))

(deftest statice-checkpointing-and-recovery-files
  (stt-make-bank)
  (stt-open-account "George" 0)
  (let ((*st-snapshot-interval* 3))
    (dotimes (i 10) (stt-deposit "George" 1)))
  (let ((db (gethash (nth-value 3 (st-parse-db-path *stt-bank*)) *st-open-databases*)))
    (is (< (stdb-log-count db) 3))
    (statice:terminate-database *stt-bank*)
    ;; a crash between the two renames of a snapshot leaves only FILE.old: it is used
    (rename-file (stdb-file db) (concatenate 'string (stdb-file db) ".old"))
    (stt-tx (*stt-bank*) (is-equal 10 (stt-account-balance (stt-account-named "George"))))
    (is (probe-file (stdb-file db)))))

(deftest statice-schema-changes-are-transactional
  (stt-make-pts 20)
  (catch 'stt-out
    (stt-tx (*stt-pts*) (statice:make-inverse-index 'stt-pt-a) (statice:make-multiple-index '(stt-pt-a stt-pt-b)) (throw 'stt-out nil)))
  (stt-tx (*stt-pts*)
    (is (not (statice:inverse-index-exists 'stt-pt-a)))
    (is (not (statice:multiple-index-exists '(stt-pt-a stt-pt-b)))))
  (stt-tx (*stt-pts*) (statice:make-inverse-index 'stt-pt-a))
  (statice:terminate-database *stt-pts*)
  (stt-tx (*stt-pts*) (is (statice:inverse-index-exists 'stt-pt-a))))

(deftest statice-unique-multiple-index-on-existing-data
  (stt-make-pts 30)
  (stt-tx (*stt-pts*) (make-stt-pt :a 1 :b 1) (make-stt-pt :a 1 :b 1))
  (is (eq :index-uniqueness (stt-error-class (lambda () (stt-tx (*stt-pts*) (statice:make-multiple-index '(stt-pt-a stt-pt-b) :unique t))))))
  (stt-tx (*stt-pts*) (is (not (statice:multiple-index-exists '(stt-pt-a stt-pt-b)))))
  (stt-tx (*stt-pts*) (statice:make-multiple-index '(stt-pt-a stt-pt-b)))
  (stt-tx (*stt-pts*) (statice:delete-multiple-index '(stt-pt-a stt-pt-b)) (is (not (statice:multiple-index-exists '(stt-pt-a stt-pt-b))))))

(statice:define-schema stt-docs (stt-doc))
(statice:define-entity-type stt-doc () ((text string) (data (vector (unsigned-byte 8)))))

(deftest statice-string-and-vector-operators
  (let* ((fs (stt-new-fs)) (p (stt-path fs "d" "docs")))
    (statice:make-database p 'stt-docs)
    (stt-tx (p)
      (let ((d (make-stt-doc :text (format nil "line one~Cline two~C~Cline four" #\Return #\Return #\Return) :data (vector 1 2 3 4 5))))
        (let (lines) (statice:do-text-lines (l (stt-doc-text d)) (push l lines)) (is-equal '("line four" "" "line two" "line one") lines))
        (let (lines) (statice:do-text-lines* (lambda (l) (push l lines)) d 'text :delimiter #\Return) (is-equal 4 (length lines)))
        (is-equal 28 (statice:attribute-value-length d 'text))
        (is-equal 5 (statice:attribute-value-length d 'data))
        (let ((target (make-array 3 :initial-element 0)))
          (statice:attribute-value-array-portion d 'data 1 4 target 0)
          (is (equalp #(2 3 4) target)))
        (statice:set-attribute-value-array-portion d 'data 0 2 (vector 9 8) 0)
        (is (equalp #(9 8 3 4 5) (stt-doc-data d)))))))

(deftest statice-user-package
  (let ((u (find-package "STATICE-USER")))
    (is (packagep u)) (is (eq u (find-package "S-U")))
    (is (eq 'statice:for-each (find-symbol "FOR-EACH" u)))
    (is (eq 'statice:with-transaction (find-symbol "WITH-TRANSACTION" u)))
    (is (eq 'car (find-symbol "CAR" u)))))

(deftest statice-listener-commands
  (let ((names (mapcar #'command-full-name *commands*)))
    (dolist (n '("Show All Statice File Systems" "Create Statice File System" "Show Database Schema" "Update Database Schema"
                 "Dump Database" "Load Database" "Copy Statice Database" "Set Database Schema Name"))
      (is (member n names :test #'string-equal)))))

(deftest statice-cluster-and-buffer-parameters-are-accepted
  (stt-make-bank)
  (is (null (dbfs:set-buffer-replacement-parameters :page-pool-factor 0.5)))
  (stt-tx (*stt-bank*) (is (typep (statice:with-cluster (nil) (make-stt-account :name "c" :balance 0)) 'stt-account))))

(deftest statice-detects-another-world-changing-the-log
  (stt-make-bank)
  (stt-open-account "George" 1)
  (let ((db (gethash (nth-value 3 (st-parse-db-path *stt-bank*)) *st-open-databases*)))
    (is (not (probe-file (concatenate 'string (stdb-file db) ".lock"))))
    ;; another world appends a commit behind our back
    (with-open-file (s (stdb-log-file db) :direction :output :if-exists :append)
      (write-string "(:COMMIT 50 ((:NEXT-ID 77)))" s) (terpri s))
    (is (eq :function-error (stt-error-class (lambda () (stt-deposit "George" 1)))))
    (is (not (probe-file (concatenate 'string (stdb-file db) ".lock"))))
    ;; reopening picks up the other world's work
    (statice:terminate-database *stt-bank*)
    (stt-deposit "George" 2)
    (stt-tx (*stt-bank*) (is-equal 3 (stt-account-balance (stt-account-named "George"))))))

(deftest statice-application-packages
  (when (find-package "STT-APP") (delete-package "STT-APP"))
  (let ((p (statice:make-statice-package "STT-APP" :nicknames '("STT-APP2"))))
    (is (eq p (find-package "STT-APP2")))
    (is (eq 'statice:for-each (find-symbol "FOR-EACH" p)))
    (is (eq 'statice:type-name (find-symbol "TYPE-NAME" p)))
    (is (eq 'car (find-symbol "CAR" p)))
    (delete-package p)))

(defun stt-file-text (path)
  (with-open-file (in path) (let ((out (make-string-output-stream))) (loop (let ((l (read-line in nil nil))) (unless l (return)) (write-line l out))) (get-output-stream-string out))))

(defun stt-write-text (path text)
  (with-open-file (out path :direction :output :if-exists :supersede) (write-string text out)))

(deftest statice-recovery-after-a-crash-at-any-point-of-the-log
  (stt-make-bank)
  (stt-open-account "Acct" 0)
  (dotimes (i 5) (stt-deposit "Acct" 1))
  (let* ((db (gethash (nth-value 3 (st-parse-db-path *stt-bank*)) *st-open-databases*))
         (sdb (stdb-file db)) (slog (stdb-log-file db)))
    (statice:terminate-database *stt-bank*)
    (let* ((snapshot-text "") (log-text ""))
      ;; terminate folded the log into the snapshot: rebuild the situation of a crash with a snapshot taken at the start
      (statice:make-database *stt-bank* 'stt-bank :if-exists :create)
      (statice:terminate-database *stt-bank*)
      (setq snapshot-text (stt-file-text sdb))
      (stt-open-account "Acct" 0)
      (dotimes (i 5) (stt-deposit "Acct" 1))
      (let ((db2 (gethash (nth-value 3 (st-parse-db-path *stt-bank*)) *st-open-databases*)))
        (setq log-text (stt-file-text (stdb-log-file db2))))
      (statice:terminate-database *stt-bank*)
      (let ((ends nil) (pos 0))
        ;; the offset at which each commit form is complete
        (loop (let ((nl (position #\Newline log-text :start pos)))
                (unless nl (return))
                (push nl ends) (setq pos (+ nl 1))))
        (setq ends (nreverse ends))
        (is-equal 6 (length ends))
        (loop for cut from 0 to (length log-text) by 7
              do (statice:terminate-database *stt-bank*)
                 (stt-write-text sdb snapshot-text)
                 (stt-write-text slog (subseq log-text 0 cut))
                 (let ((complete (count-if (lambda (e) (<= e cut)) ends)) (got nil))
                   (setq got (stt-tx (*stt-bank*) (let ((a (stt-account-named "Acct"))) (and a (stt-account-balance a)))))
                   (is-equal (if (= complete 0) nil (- complete 1)) got)))))))
