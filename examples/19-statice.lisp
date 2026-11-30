;;; Statice: a persistent object database with transactions, indexes and an associative query form.
;;; expect: Total in the bank: 160
(in-package :statice-user)   ; uses COMMON-LISP and STATICE; write your own application packages the same way

;; A Statice file system is a name for a host directory; this one lives only in this Lisp world.
(let ((dir (format nil "/tmp/neogenera-statice-demo-~D/" (get-universal-time))))
  (ignore-errors (delete-statice-file-system "demo"))
  (create-statice-file-system "demo" :directory dir :save nil))

;;; ---- the bank example of the Statice tutorial ------------------------------------------------------------------

(define-schema bank (account))
(define-entity-type account ()
  ((name string :inverse account-named :unique t :inverse-index t)
   (balance integer)))

(defvar *bank* "demo:>finance>bank")
(make-database *bank* 'bank :if-exists :create)

(defun open-account (name balance)
  (with-database (db *bank*) (with-transaction () (make-account :name name :balance balance))))

(defun transfer (from to amount)
  (with-database (db *bank*)
    (with-transaction ()
      (decf (account-balance (account-named from)) amount)
      (incf (account-balance (account-named to)) amount)
      (when (minusp (account-balance (account-named from)))
        (error "Insufficient funds in ~A's account" from)))))

(defun bank-total ()
  (with-database (db *bank*)
    (with-transaction ()
      (let ((sum 0)) (for-each ((a account)) (incf sum (account-balance a))) sum))))

(open-account "George" 110)
(open-account "Fred" 50)
(format t "~&Total in the bank: ~D~%" (bank-total))

;; The failed transfer is atomic: the withdrawal is undone together with everything else the transaction did.
(handler-case (transfer "Fred" "George" 500) (error (e) (format t "Refused: ~A~%" e)))
(format t "Total after the refused transfer: ~D~%" (bank-total))
(transfer "George" "Fred" 30)

;; The database is persistent: terminate it (forget it in this Lisp world) and open it again from disk.
(terminate-database *bank*)
(with-database (db *bank*)
  (with-transaction ()
    (for-each ((a account) (:order-by (account-name a) ascending))
      (format t "  ~A has ~D~%" (account-name a) (account-balance a)))))

;;; ---- a schema with relationships, sets and indexes ---------------------------------------------------------------

(define-schema school (person student course))
(define-entity-type person ()
  ((name string :unique t :no-nulls t :inverse person-named :inverse-index t)
   (born integer)))
(define-entity-type course ()
  ((title string :inverse course-titled)
   (credits integer))
  (:multiple-index (title credits)))
(define-entity-type student (person)
  ((courses (set-of course) :inverse course-students)))

(defvar *school* "demo:>school")
(make-database *school* 'school :if-exists :create)

(with-database (db *school*)
  (with-transaction ()
    (let ((algebra (make-course :title "Algebra" :credits 4))
          (poetry (make-course :title "Poetry" :credits 2))
          (history (make-course :title "History" :credits 3)))
      (make-student :name "Ada" :born 1815 :courses (list algebra history))
      (make-student :name "Emmy" :born 1882 :courses (list algebra))
      (make-student :name "Sappho" :born -630 :courses (list poetry))
      (make-person :name "The Dean" :born 1950))))

(with-database (db *school*)
  (with-transaction ()
    (let ((names nil))
      (for-each ((s student) (:where (> (person-born s) 1800)) (:order-by (person-born s) descending))
        (push (person-name s) names))
      (format t "Students born after 1800, oldest last: ~{~A~^, ~}~%" (reverse names)))
    (let ((algebra (first (course-titled "Algebra"))))
      (format t "Taking Algebra: ~{~A~^, ~}~%" (sort (mapcar #'person-name (course-students algebra)) #'string<)))
    (format t "People: ~D, students: ~D~%" (count-entities* 'person) (count-entities* 'student))))

;; Indexes change speed, never results: the planner reports what it used.
(with-database (db *school*) (with-transaction () (make-inverse-index 'person-born)))
(with-database (db *school*)
  (with-transaction ()
    (for-each ((p person) (:where (< (person-born p) 0))) (format t "Born before the common era: ~A~%" (person-name p)))
    (format t "Query plan: ~S~%" *last-query-plan*)))

(terminate-database *bank*) (terminate-database *school*)
(delete-database *bank*) (delete-database *school*)
(delete-statice-file-system "demo")
