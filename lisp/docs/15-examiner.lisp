;;;; 15-examiner.lisp -- more of the Genera Document Examiner for the documentation viewer.
;;;;
;;;; Show Candidates (searching with a choice of strategy), Show Overview (where a topic sits and who refers to
;;;; it), Show Table of Contents, Reselect Candidates (the searches made so far), several named viewers, and
;;;; private documents (the bookmarks saved under a name, read back later as one document).
;;;;
;;;; Pages of the viewer are topics: a document name or symbol, or one of the viewer's own pages, a cons
;;;; (:search . query), (:candidates strategy . query), (:overview . topic), (:toc . topic), (:private . name)
;;;; or (:reselect).  See 10-viewer.lisp for the window, and :doc examiner for the user's view.

(in-package :cl)

(defvar *candidate-strategies* '("smart" "substring" "prefix" "keyword" "exact")
  "The ways :show-candidates can match: smart (ranked full text), substring and prefix (of a topic's name or title),
keyword (the keywords of a document) and exact (the whole name).")

(defvar *candidate-history* nil "The candidate lists shown so far, newest first (see :reselect-candidates).")

(defun note-candidate-list (topic)
  "Remember TOPIC for Reselect Candidates when it is a list of candidates (a search, candidates or table of contents)."
  (when (and (consp topic) (member (car topic) '(:search :candidates :toc)))
    (setq *candidate-history* (cons topic (remove topic *candidate-history* :test #'equal)))
    (when (> (length *candidate-history*) 20) (setq *candidate-history* (subseq *candidate-history* 0 20))))
  topic)

(define-presentation-type 'doc-page '(t))      ; a page of the viewer itself (a candidate list, overview, ...): clicking shows it

(define-presentation-command (show-page doc-page :documentation "Show this page" :default t) (page) (show-doc page))

;;; ---- candidates ---------------------------------------------------------------------------------------------

(defun %topic-text (key)
  (string-downcase (if (symbolp key) (symbol-name key) (princ-to-string key))))

(defun %doc-index-entries ()
  (unless *doc-index* (doc-index-build))
  (doc-search-index-entries *doc-index*))

(defun doc-candidate-list (query strategy)
  "The topics that match QUERY by STRATEGY (a string from *CANDIDATE-STRATEGIES*): a list of (key kind title),
documents first.  The smart strategy is the ranked full-text search."
  (let ((q (string-downcase (string-trim " " query))) (strategy (string-downcase strategy)))
    (unless (member strategy *candidate-strategies* :test #'string=)
      (error "Unknown strategy ~A (use ~{~A~^, ~})" strategy *candidate-strategies*))
    (flet ((entry-match (pred)
             (let ((hits nil))
               (loop for e across (%doc-index-entries)
                     do (when (funcall pred (%topic-text (first e)) (string-downcase (third e)))
                          (setq hits (cons (list (first e) (second e) (third e)) hits))))
               (let ((hits (nreverse hits)))
                 (append (remove :symbol hits :key #'second) (remove :document hits :key #'second))))))
      (cond ((string= q "") nil)
            ((string= strategy "smart")
             (mapcar (lambda (r) (list (second r) (third r) (fourth r))) (search-documentation q 40)))
            ((string= strategy "substring")
             (entry-match (lambda (name title) (or (%string-search q name 0) (%string-search q title 0)))))
            ((string= strategy "prefix")
             (entry-match (lambda (name title) (or (%starts-with name q) (%starts-with title q)))))
            ((string= strategy "exact")
             (entry-match (lambda (name title) (or (string= name q) (string= title q)))))
            (t                                ; keyword: documents with a keyword that starts with a query word
             (let ((words (doc-tokenize q)) (hits nil))
               (dolist (d *documents*)
                 (when (some (lambda (k) (let ((kt (%topic-text k))) (some (lambda (w) (%starts-with kt w)) words)))
                             (doc-keywords d))
                   (setq hits (cons (list (doc-name d) :document (doc-title d)) hits))))
               (nreverse hits)))))))

(defun %split-strategy (text)
  "TEXT is \"[strategy] words\": (values strategy words)."
  (let* ((toks (%split-tokens text)) (first (and toks (string-downcase (car toks)))))
    (if (and first (cdr toks) (member first *candidate-strategies* :test #'string=))
        (values first (%rest-after-tokens text 1))
        (values "smart" (string-trim " " text)))))

(defun %candidates-topic (text)
  (multiple-value-bind (strategy words) (%split-strategy text)
    (cons :candidates (cons strategy words))))

(defun candidates-producer (strategy query)
  (lambda (w out)
    (declare (ignore w))
    (let ((hits (doc-candidate-list query strategy)))
      (with-style (out :bold) (format out "Candidates: ~A  (~A, ~D topic~:P)~%" query strategy (length hits)))
      (with-style (out :dim)
        (format out "Click a topic to read it; the right button gives its overview.  Other strategies: ~{~A~^ ~}~%"
                (remove strategy *candidate-strategies* :test #'string=)))
      (terpri out)
      (dolist (h hits)
        (write-string "  " out)
        (with-style (out :link) (with-output-as-presentation (out (first h) 'doc-ref) (write-string (third h) out)))
        (with-style (out :dim)
          (format out "  [~A]" (string-downcase (symbol-name (second h))))
          (let ((d (resolve-topic (first h))))
            (when d (format out "  ~A" (let ((s (doc-summary d))) (if (> (length s) 50) (%string-concat (subseq s 0 47) "...") s))))))
        (terpri out))
      (when (null hits) (format out "  nothing found~%")))))

;;; ---- overview and table of contents ---------------------------------------------------------------------

(defun %node-topics (nodes)
  "The topics NODES (document nodes) refer to, in order, with repeats."
  (let ((acc nil))
    (labels ((scan (ns)
               (dolist (n ns)
                 (when (consp n)
                   (cond ((member (car n) '(:ref :fn)) (setq acc (cons (cadr n) acc)))
                         ((member (car n) '(:p :em :strong)) (scan (cdr n)))
                         ((eq (car n) :see-also) (dolist (x (cdr n)) (setq acc (cons x acc))))
                         ((member (car n) '(:ul :ol)) (dolist (i (cdr n)) (scan i))))))))
      (scan nodes))
    (nreverse acc)))

(defun doc-referenced-by (topic)
  "The documents (names) whose text refers to TOPIC."
  (let ((acc nil))
    (dolist (d *documents*)
      (when (and (not (eq (doc-name d) topic)) (member topic (%node-topics (doc-nodes d))))
        (setq acc (cons (doc-name d) acc))))
    (nreverse acc)))

(defun doc-outline (doc)
  "The headings of DOC: a list of (level text)."
  (let ((acc nil))
    (dolist (n (doc-nodes doc))
      (when (eq (car n) :h)
        (let ((text (inline-text (cddr n))))
          (unless (and (eql (cadr n) 1) (string= text (doc-title doc))) (setq acc (cons (list (cadr n) text) acc))))))
    (nreverse acc)))

(defun %category-name (c) (string-capitalize (substitute #\Space #\- (if c (symbol-name c) "other"))))

(defun %topic-document (topic)
  (handler-case (resolve-topic (if (and (symbolp topic) (find-document topic)) topic topic)) (error (e) (declare (ignore e)) nil)))

(defun %write-topic-links (out topics)
  (let ((first t))
    (dolist (x topics)
      (let ((d (resolve-topic x)))
        (when d
          (write-string (if first "  " ", ") out) (setq first nil)
          (with-style (out :link) (with-output-as-presentation (out x 'doc-ref) (write-string (doc-title d) out))))))
    (if first (format out "  none~%") (terpri out))))

(defun overview-producer (topic)
  (lambda (w out)
    (declare (ignore w))
    (let ((d (%topic-document topic)))
      (if (null d)
          (format out "No documentation for ~A~%" topic)
          (let* ((key (doc-name d)) (cat (doc-category d))
                 (same (remove key (mapcar #'doc-name (remove-if-not (lambda (x) (eq (doc-category x) cat)) *documents*))))
                 (outline (doc-outline d)))
            (with-style (out :bold) (format out "Overview: ~A~%" (doc-title d)))
            (with-style (out :dim) (format out "~A~%" (make-string (min 60 (+ 10 (length (doc-title d)))) #\=)))
            (terpri out)
            (format out "Kind        ~A~%" (if (find-document key) "document" (format nil "documented symbol~@[ (~{~(~A~)~^, ~})~]" (symbol-kinds key))))
            (when (and (symbolp key) (symbol-package key))
              (format out "Package     ~A~%" (package-name (symbol-package key))))
            (when (find-document key)
              (write-string "Part of     " out)
              (with-style (out :link)
                (with-output-as-presentation (out (cons :toc cat) 'doc-page) (write-string (%category-name cat) out)))
              (terpri out))
            (when (doc-keywords d)
              (write-string "Keywords    " out)
              (let ((first t))
                (dolist (k (doc-keywords d))
                  (unless first (write-string ", " out)) (setq first nil)
                  (with-style (out :link)
                    (with-output-as-presentation (out (cons :candidates (cons "keyword" (%topic-text k))) 'doc-page)
                      (write-string (%topic-text k) out)))))
              (terpri out))
            (when (and (find-document key) same)
              (terpri out) (with-style (out :bold) (format out "At the same level~%"))
              (%write-topic-links out same))
            (when outline
              (terpri out) (with-style (out :bold) (format out "Includes~%"))
              (dolist (h outline) (format out "  ~A~A~%" (make-string (* 2 (- (first h) 2)) #\Space) (second h))))
            (let ((refs (remove-duplicates (remove key (%node-topics (doc-nodes d))) :test #'equal :from-end t)))
              (setq refs (remove-if-not #'resolve-topic refs))
              (when refs (terpri out) (with-style (out :bold) (format out "Refers to~%")) (%write-topic-links out refs)))
            (let ((by (doc-referenced-by key)))
              (when by (terpri out) (with-style (out :bold) (format out "Referred to by~%")) (%write-topic-links out by)))
            (terpri out)
            (with-style (out :link)
              (with-output-as-presentation (out key 'doc-ref) (write-string "[Read the documentation]" out)))
            (terpri out))))))

(defun toc-producer (topic)
  "The table of contents of TOPIC: of all the documentation (NIL), of a category, or of one document."
  (cond ((null topic) (contents-producer))
        ((and (keywordp topic) (not (find-document topic)) (find topic *documents* :key #'doc-category))
         (lambda (w out)
           (declare (ignore w))
           (with-style (out :bold) (format out "Table of contents: ~A~%" (%category-name topic)))
           (terpri out)
           (dolist (d *documents*)
             (when (eq (doc-category d) topic)
               (write-string "  " out)
               (with-style (out :link) (with-output-as-presentation (out (doc-name d) 'doc-ref) (write-string (doc-title d) out)))
               (with-style (out :dim) (format out "  ~A" (doc-summary d)))
               (terpri out)))))
        (t (lambda (w out)
             (declare (ignore w))
             (let ((d (%topic-document topic)))
               (if (null d)
                   (format out "No documentation for ~A~%" topic)
                   (progn
                     (with-style (out :bold) (format out "Table of contents: ~A~%" (doc-title d)))
                     (terpri out)
                     (let ((outline (doc-outline d)))
                       (if (null outline)
                           (format out "  (no sections)~%")
                           (dolist (h outline) (format out "  ~A~A~%" (make-string (* 2 (- (first h) 2)) #\Space) (second h)))))
                     (terpri out)
                     (with-style (out :link)
                       (with-output-as-presentation (out (doc-name d) 'doc-ref) (write-string "[Read it]" out)))
                     (terpri out))))))))

(defun reselect-producer ()
  (lambda (w out)
    (declare (ignore w))
    (with-style (out :bold) (format out "Candidate lists so far (newest first)~%"))
    (terpri out)
    (dolist (c *candidate-history*)
      (write-string "  " out)
      (with-style (out :link) (with-output-as-presentation (out c 'doc-page) (write-string (%special-topic-title c) out)))
      (terpri out))
    (when (null *candidate-history*)
      (format out "  none yet: use :show-candidates, :search-doc or :show-table-of-contents~%"))))

;;; ---- private documents ------------------------------------------------------------------------------------

(defun private-document-directory ()
  "Where private documents are kept: the private/ directory beside the settings file."
  (let* ((sp (settings-path)) (slash (and sp (position #\/ sp :from-end t))))
    (unless (and sp slash) (error "No place to keep private documents: HOME is not set (or set NEOGENERA_HOME)"))
    (%string-concat (subseq sp 0 slash) "/private")))

(defun %private-name-ok (name)
  (and (stringp name) (> (length name) 0) (< (length name) 60)
       (every (lambda (c) (or (alphanumericp c) (member c '(#\- #\_)))) name)))

(defun private-document-path (name)
  (unless (%private-name-ok name) (error "A private document name uses letters, digits, - and _ (got ~S)" name))
  (%string-concat (private-document-directory) "/" name ".lisp"))

(defun save-private-document (name &optional (topics *doc-bookmarks*))
  "Write TOPICS (default: the bookmarks) as the private document NAME.  Returns the file."
  (let ((topics (remove-if-not #'resolve-topic topics)) (path (private-document-path name)))
    (when (null topics) (error "Nothing to save: bookmark some topics first (b in the documentation window)"))
    (let ((dir (private-document-directory)))
      (%make-directory (subseq dir 0 (position #\/ dir :from-end t)))    ; the settings directory may not exist yet
      (%make-directory dir))
    (let ((tmp (%string-concat path ".tmp")))
      (with-open-file (s tmp :direction :output)
        (format s ";;;; NeoGenera private document ~A: the topics, in order.  Data only; never evaluated.~%" name)
        (let ((*package* (find-package "COMMON-LISP"))) (prin1 topics s) (terpri s)))
      (unless (%rename-file tmp path) (error "Cannot write ~A" path)))
    path))

(defun private-document-topics (name)
  "The topics of the private document NAME that still have documentation."
  (let ((path (private-document-path name)))
    (unless (probe-file path) (error "No private document ~A (:show-private-documents lists them)" name))
    (let ((*read-eval* nil) (*package* (find-package "COMMON-LISP")))
      (with-open-file (s path)
        (let ((form (read s nil nil)))
          (unless (listp form) (error "~A is not a private document" path))
          (remove-if-not (lambda (x) (and (or (symbolp x) (stringp x)) x
                                          (handler-case (resolve-topic x) (error (e) (declare (ignore e)) nil))))
                         form))))))

(defun private-document-names ()
  "The names of the saved private documents, sorted."
  (let ((dir (ignore-errors (private-document-directory))) (acc nil))
    (when (and dir (probe-file dir))
      (dolist (e (%list-directory (%string-concat dir "/")))
        (let ((n (car e)))
          (when (and (> (length n) 5) (string= (subseq n (- (length n) 5)) ".lisp"))
            (setq acc (cons (subseq n 0 (- (length n) 5)) acc))))))
    (sort acc #'string<)))

(defun private-document-producer (name)
  (lambda (w out)
    (declare (ignore w))
    (let ((topics (private-document-topics name)) (first t))
      (with-style (out :bold) (format out "Private document: ~A  (~D topic~:P)~%" name (length topics)))
      (dolist (tp topics)
        (let ((d (resolve-topic tp)))
          (unless first (terpri out) (with-style (out :dim) (format out "~A~%" (make-string 60 #\-))) (terpri out))
          (setq first nil)
          (render-document d out))))))

;;; ---- the viewer's own pages ---------------------------------------------------------------------------------

(defun %special-topic-title (topic)
  (case (car topic)
    (:search (%string-concat "search " (cdr topic)))
    (:candidates (format nil "candidates (~A) ~A" (cadr topic) (cddr topic)))
    (:overview (format nil "overview of ~A" (let ((d (%topic-document (cdr topic)))) (if d (doc-title d) (cdr topic)))))
    (:toc (format nil "contents of ~A" (let ((d (%topic-document (cdr topic))))
                                         (cond (d (doc-title d)) ((keywordp (cdr topic)) (%category-name (cdr topic))) (t (cdr topic))))))
    (:private (%string-concat "private document " (cdr topic)))
    (:reselect "candidate lists")
    (t (princ-to-string topic))))

(defun %special-topic-producer (topic)
  (case (car topic)
    (:search (search-producer (cdr topic)))
    (:candidates (candidates-producer (cadr topic) (cddr topic)))
    (:overview (overview-producer (cdr topic)))
    (:toc (toc-producer (cdr topic)))
    (:private (private-document-producer (cdr topic)))
    (:reselect (reselect-producer))
    (t (error "Unknown page ~A" topic))))

(define-presentation-command (show-overview doc-ref :documentation "Overview (where it fits, who refers to it)") (topic)
  (show-doc (cons :overview topic)))
(define-presentation-command (show-topic-contents doc-ref :documentation "Table of contents") (topic)
  (show-doc (cons :toc topic)))
(define-presentation-command (bookmark-topic-here doc-ref :documentation "Insert a bookmark") (topic)
  (bookmark-topic topic)
  (when *wm* (setf (wm-message *wm*) (format nil "Bookmarked: ~A" (let ((d (resolve-topic topic))) (if d (doc-title d) topic))))))

;;; ---- commands -------------------------------------------------------------------------------------------------

(defun %need-topic (text)
  "The topic named by TEXT (a document name or a symbol), or an error."
  (let ((k (intern (string-upcase text) "KEYWORD")))
    (cond ((find-document k) k)
          ((and (find k *documents* :key #'doc-category)) k)
          ((resolve-topic text) (or (%find-symbol-named text) k))
          (t (error "No documentation for ~A (try :show-candidates ~A)" text text)))))

(define-command (show-candidates :documentation "Find topics: :show-candidates [smart|substring|prefix|keyword|exact] WORDS")
    ((words string :prompt "Look for"))
  (show-doc (%candidates-topic words)))
(define-command (candidates :documentation "Same as :show-candidates") ((words string :prompt "Look for"))
  (show-doc (%candidates-topic words)))
(define-command (show-overview :documentation "Where a topic fits in the documentation, and what refers to it")
    ((topic word :prompt "Topic"))
  (show-doc (cons :overview (%need-topic topic))))
(define-command (overview :documentation "Same as :show-overview") ((topic word :prompt "Topic"))
  (show-doc (cons :overview (%need-topic topic))))
(define-command (show-table-of-contents :documentation "Sections of a document, or the documents of a category")
    ((topic word :default ""))
  (show-doc (if (string= topic "") :contents (cons :toc (%need-topic topic)))))
(define-command (reselect-candidates :documentation "Go back to a candidate list shown earlier") ()
  (show-doc (list :reselect)))

(defun %viewer-window (name wm)
  (find-doc-window wm name))

(define-command (select-viewer :documentation "Switch to a documentation viewer, creating it when it does not exist")
    ((name word :prompt "Viewer name"))
  (unless *wm* (error "Viewers need the window system (--ui)"))
  (let ((existing (%viewer-window name *wm*)))
    (setq *current-viewer* name)
    (if existing
        (wm-raise *wm* existing)
        (open-doc-window *wm* :contents name))
    (format t "~&Current viewer: ~A~%" name)))
(define-command (show-viewers :documentation "List the documentation viewers") ()
  (let ((names (if *wm* (mapcar #'doc-window-viewer (doc-viewers *wm*)) nil)))
    (if (null names)
        (format t "~&No viewers open (:doc opens one; :select-viewer NAME makes a named one)~%")
        (dolist (n names) (format t "~&  ~A~A~%" n (if (string= n *current-viewer*) "   (current)" ""))))))
(define-command (remove-viewer :documentation "Close a documentation viewer") ((name word :prompt "Viewer name"))
  (let ((w (and *wm* (%viewer-window name *wm*))))
    (unless w (error "No viewer named ~A" name))
    (wm-close-window *wm* w)
    (when (string= name *current-viewer*) (setq *current-viewer* "Default"))
    (format t "~&Removed viewer ~A~%" name)))

(define-command (save-private-document :documentation "Save the bookmarks as a private document: :save-private-document NAME")
    ((name word :prompt "Name"))
  (format t "~&Saved ~D bookmark~:P as ~A~%" (length *doc-bookmarks*) (save-private-document name)))
(define-command (read-private-document :documentation "Show a private document (all its topics, in one viewer page)")
    ((name word :prompt "Name"))
  (private-document-topics name)                  ; fail early with a clear message
  (show-doc (cons :private name)))
(define-command (load-private-document :documentation "Make a private document's topics the bookmarks")
    ((name word :prompt "Name"))
  (setq *doc-bookmarks* (private-document-topics name))
  (format t "~&~D bookmark~:P loaded from ~A~%" (length *doc-bookmarks*) name))
(define-command (show-private-documents :documentation "List the saved private documents") ()
  (let ((names (private-document-names)))
    (if (null names)
        (format t "~&No private documents (bookmark topics, then :save-private-document NAME)~%")
        (dolist (n names) (format t "~&  ~A~%" n)))))
