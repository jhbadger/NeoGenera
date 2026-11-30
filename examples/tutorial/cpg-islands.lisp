;;; A second program for the Program Development Tutorial: finding CpG islands in a DNA sequence.
;;;
;;; A CpG island is a stretch of DNA that is rich in G and C and in which the dinucleotide CG is not as rare as it is
;;; elsewhere.  We call a window an island candidate when its GC fraction is at least MIN-GC and its observed/expected
;;; CpG ratio  (count of CG * length) / (count of C * count of G)  is at least MIN-RATIO; overlapping candidates are
;;; merged into islands.

(defun count-dinucleotide (pair string &key (start 0) (end (length string)))
  "How many times the two-letter PAIR occurs in STRING between START and END."
  (let ((n 0))
    (do ((i start (+ i 1)))
        ((>= (+ i 1) end) n)
      (when (and (char= (char string i) (char pair 0))
                 (char= (char string (+ i 1)) (char pair 1)))
        (incf n)))))

(defun count-base (base string &key (start 0) (end (length string)))
  "How many times the character BASE occurs in STRING between START and END."
  (count base string :start start :end end))

(defun cpg-ratio (string &key (start 0) (end (length string)))
  "The observed/expected CpG ratio of STRING between START and END (0 if there is no C or no G)."
  (let ((c (count-base #\C string :start start :end end))
        (g (count-base #\G string :start start :end end)))
    (if (or (= c 0) (= g 0))
        0
        (/ (* (count-dinucleotide "CG" string :start start :end end) (- end start))
           (* c g)))))

(defun gc-fraction (string &key (start 0) (end (length string)))
  "The fraction of the residues of STRING between START and END that are G or C."
  (if (= start end)
      0
      (/ (+ (count-base #\G string :start start :end end)
            (count-base #\C string :start start :end end))
         (- end start))))

(defun island-candidate-p (string start end min-gc min-ratio)
  (and (>= (gc-fraction string :start start :end end) min-gc)
       (>= (cpg-ratio string :start start :end end) min-ratio)))

(defun scan-cpg-islands (string &key (window 100) (step 10) (min-gc 0.5) (min-ratio 0.6))
  "Scan STRING (upper case DNA) with a window of WINDOW residues advancing by STEP, and return the CpG islands as a
list of (start . end) pairs, zero-based and half-open, with overlapping windows merged."
  (let ((islands '()))
    (do ((start 0 (+ start step)))
        ((> (+ start window) (length string)))
      (let ((end (+ start window)))
        (when (island-candidate-p string start end min-gc min-ratio)
          (if (and islands (<= start (cdr (car islands))))
              (setf (cdr (car islands)) end)          ; overlaps the previous island: extend it
              (push (cons start end) islands)))))
    (nreverse islands)))

(defun scan-sequence-for-cpg-islands (sequence &rest keys)
  "Like SCAN-CPG-ISLANDS, for a bioseq or a string."
  (apply #'scan-cpg-islands
         (string-upcase (if (stringp sequence) sequence (bioseq-residues sequence)))
         keys))

;;; A deterministic test sequence: 300 bases of AT-rich sequence, a 200-base island that is rich in CG, then more
;;; AT-rich sequence.
(defun make-test-sequence ()
  (concatenate 'string
               (make-string 300 :initial-element #\A)
               (apply #'concatenate 'string (make-list 50 :initial-element "CGCG"))
               (make-string 300 :initial-element #\T)))

;;; The command:  :Find CpG Islands  followed by a sequence.
(define-command (find-cpg-islands :documentation "Find CpG islands in a DNA sequence given as a string")
    ((sequence string :prompt "DNA sequence"))
  (let ((islands (scan-sequence-for-cpg-islands sequence)))
    (if islands
        (dolist (i islands)
          (format t "~&CpG island ~D-~D (~D bases)~%" (car i) (cdr i) (- (cdr i) (car i))))
        (format t "~&No CpG islands found.~%"))
    (length islands)))
