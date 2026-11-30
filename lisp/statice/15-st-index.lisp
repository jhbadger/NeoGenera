;;;; 15-st-index.lisp -- Statice: ordered index structures.
;;;;
;;;; An ST-ORD is an ordered multiset of entries kept in small sorted chunks (a two-level B+ tree): lookups binary-search the chunk
;;;; list and then one chunk, inserts and deletes shift at most CHUNK-MAX entries.  Entries are compared by a caller-supplied
;;;; three-way comparator; range scans take monotone predicates that say where the range starts and where it ends.

(in-package :cl)

(defparameter +st-chunk-max+ 64)

(defstruct (st-ord (:copier nil))
  (chunks (make-array 4 :adjustable t :fill-pointer 0))
  (count 0)
  cmp)                    ; (lambda (entry-a entry-b)) -> -1 0 1

(defun st-new-chunk () (make-array 8 :adjustable t :fill-pointer 0))

(defun st-chunk-last (chunk) (aref chunk (- (length chunk) 1)))

(defun st-ord-find-chunk (ord pred)
  "Index of the first chunk whose last entry satisfies the monotone predicate PRED, or the number of chunks."
  (let ((lo 0) (hi (length (st-ord-chunks ord))))
    (loop (when (>= lo hi) (return lo))
          (let ((mid (floor (+ lo hi) 2)))
            (if (funcall pred (st-chunk-last (aref (st-ord-chunks ord) mid)))
                (setq hi mid)
                (setq lo (+ mid 1)))))))

(defun st-chunk-find (chunk pred)
  "Index of the first entry of CHUNK satisfying the monotone predicate PRED, or its length."
  (let ((lo 0) (hi (length chunk)))
    (loop (when (>= lo hi) (return lo))
          (let ((mid (floor (+ lo hi) 2)))
            (if (funcall pred (aref chunk mid)) (setq hi mid) (setq lo (+ mid 1)))))))

(defun st-chunk-insert-at (chunk pos entry)
  (vector-push-extend entry chunk)
  (let ((i (- (length chunk) 1)))
    (loop (when (<= i pos) (return))
          (setf (aref chunk i) (aref chunk (- i 1)))
          (setq i (- i 1))))
  (setf (aref chunk pos) entry))

(defun st-chunk-delete-at (chunk pos)
  (let ((n (length chunk)) (i pos))
    (loop (when (>= i (- n 1)) (return))
          (setf (aref chunk i) (aref chunk (+ i 1)))
          (setq i (+ i 1)))
    (vector-pop chunk)))

(defun st-ord-insert (ord entry)
  (let* ((cmp (st-ord-cmp ord)) (chunks (st-ord-chunks ord))
         (pred (lambda (e) (>= (funcall cmp e entry) 0))))
    (if (= (length chunks) 0)
        (let ((c (st-new-chunk))) (vector-push-extend entry c) (vector-push-extend c chunks))
        (let* ((ci (min (st-ord-find-chunk ord pred) (- (length chunks) 1)))
               (chunk (aref chunks ci))
               (pos (st-chunk-find chunk pred)))
          (st-chunk-insert-at chunk pos entry)
          (when (> (length chunk) +st-chunk-max+)
            (let* ((half (floor (length chunk) 2)) (right (st-new-chunk)))
              (loop for i from half below (length chunk) do (vector-push-extend (aref chunk i) right))
              (setf (fill-pointer chunk) half)
              (vector-push-extend nil chunks)
              (let ((j (- (length chunks) 1)))
                (loop (when (<= j (+ ci 1)) (return))
                      (setf (aref chunks j) (aref chunks (- j 1)))
                      (setq j (- j 1))))
              (setf (aref chunks (+ ci 1)) right)))))
    (setf (st-ord-count ord) (+ (st-ord-count ord) 1))
    entry))

(defun st-ord-delete (ord entry)
  "Remove the entry comparing equal to ENTRY; true if there was one."
  (let* ((cmp (st-ord-cmp ord)) (chunks (st-ord-chunks ord))
         (pred (lambda (e) (>= (funcall cmp e entry) 0)))
         (ci (st-ord-find-chunk ord pred)))
    (when (< ci (length chunks))
      (let* ((chunk (aref chunks ci)) (pos (st-chunk-find chunk pred)))
        (when (and (< pos (length chunk)) (eql (funcall cmp (aref chunk pos) entry) 0))
          (st-chunk-delete-at chunk pos)
          (when (= (length chunk) 0)
            (let ((j ci) (n (length chunks)))
              (loop (when (>= j (- n 1)) (return))
                    (setf (aref chunks j) (aref chunks (+ j 1)))
                    (setq j (+ j 1)))
              (vector-pop chunks)))
          (setf (st-ord-count ord) (- (st-ord-count ord) 1))
          t)))))

(defun st-ord-scan (ord lo-pred hi-pred fn &optional reverse)
  "Call FN on the entries from the first satisfying LO-PRED up to (not including) the first satisfying HI-PRED, in order
(or in reverse order).  A NIL predicate leaves that end open.  FN must not change ORD."
  (let* ((chunks (st-ord-chunks ord)) (n (length chunks))
         (ci (if lo-pred (st-ord-find-chunk ord lo-pred) 0))
         (first t) (acc nil) (done nil))
    (loop
      (when (or done (>= ci n)) (return))
      (let* ((chunk (aref chunks ci))
             (pos (if (and first lo-pred) (st-chunk-find chunk lo-pred) 0)))
        (setq first nil)
        (loop
          (when (>= pos (length chunk)) (return))
          (let ((e (aref chunk pos)))
            (when (and hi-pred (funcall hi-pred e)) (setq done t) (return))
            (if reverse (push e acc) (funcall fn e))
            (setq pos (+ pos 1))))
        (setq ci (+ ci 1))))
    (when reverse (dolist (e acc) (funcall fn e)))
    nil))

(defun st-ord-map (ord fn)
  (let ((chunks (st-ord-chunks ord)))
    (dotimes (ci (length chunks))
      (let ((chunk (aref chunks ci)))
        (dotimes (i (length chunk)) (funcall fn (aref chunk i)))))))

(defun st-ord-entries (ord)
  (let ((acc nil)) (st-ord-map ord (lambda (e) (push e acc))) (nreverse acc)))
