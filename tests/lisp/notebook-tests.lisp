;;;; notebook-tests.lisp -- the notebook file format: parsing, writing, round trips.

(in-package :cl)

(defun %nbt-lines (&rest lines) (join-lines lines))
(defun %nbt-kinds (cells) (mapcar #'nbc-kind cells))

(defparameter *nbt-sample*
  (%nbt-lines "# Demo" "" "Some *commentary*." "" "```lisp" "(+ 1 2)" "```" "" "```output" "=> 3" "```" ""
              "More text, with an example in another language:" "" "```python" "print(1)" "```" ""
              "```c" "int main(void) { return 0; }" "```"))

(deftest notebook-parse-basic
  (let ((cells (parse-notebook *nbt-sample*)))
    (is-equal '(:markdown :code :markdown :code) (%nbt-kinds cells))
    (is-equal "lisp" (nbc-lang (second cells)))
    (is-equal "(+ 1 2)" (nbc-source (second cells)))
    (is-equal "=> 3" (nbc-output (second cells)))
    (is-equal nil (nbc-output (fourth cells)))
    (is-equal "c" (nbc-lang (fourth cells)))
    (is-equal "# Demo

Some *commentary*." (nbc-source (first cells)))
    ;; a fence in an unknown language is commentary, kept exactly
    (is (search "```python" (nbc-source (third cells))))
    (is (search "print(1)" (nbc-source (third cells))))
    (is-equal "Demo" (notebook-title cells))))

(deftest notebook-round-trip
  (is-equal *nbt-sample* (notebook-string (parse-notebook *nbt-sample*)))
  (is-equal "" (notebook-string nil))
  (is-equal nil (parse-notebook ""))
  (is-equal nil (parse-notebook (%nbt-lines "" "  " "")))
  (is-equal "Untitled" (notebook-title nil)))

(deftest notebook-normalises-layout
  (let* ((messy (%nbt-lines "" "" "intro" "" "" "" "```lisp" "(f)" "```" "" "" "" "```output" "x" "```" "```lisp" "(g)" "```" "" "tail" "" ""))
         (cells (parse-notebook messy)) (once (notebook-string cells)))
    (is-equal '(:markdown :code :code :markdown) (%nbt-kinds cells))
    (is-equal "x" (nbc-output (second cells)))
    (is-equal nil (nbc-output (third cells)))
    (is-equal (%nbt-lines "intro" "" "```lisp" "(f)" "```" "" "```output" "x" "```" "" "```lisp" "(g)" "```" "" "tail") once)
    (is-equal once (notebook-string (parse-notebook once)))))                ; and it is stable

(deftest notebook-static-and-orphan-blocks
  (let ((cells (parse-notebook (%nbt-lines "Look:" "" "```lisp static" "(not-run)" "```" "" "```output" "orphan" "```" "" "```lisp" "(run)" "```"))))
    (is-equal '(:markdown :code) (%nbt-kinds cells))
    (is (search "(not-run)" (nbc-source (first cells))))
    (is (search "orphan" (nbc-source (first cells))))
    (is-equal "(run)" (nbc-source (second cells)))))

(deftest notebook-attributes-and-case
  (let ((cells (parse-notebook (%nbt-lines "```Lisp hidden slow" "(x)" "```"))))
    (is-equal "lisp" (nbc-lang (first cells)))
    (is-equal "hidden slow" (nbc-attrs (first cells)))
    (is-equal (%nbt-lines "```lisp hidden slow" "(x)" "```") (notebook-string cells))))

(deftest notebook-long-fences
  (let* ((src (%nbt-lines "(princ \"" "```" "\")"))
         (c (make-code-cell src "lisp" (%nbt-lines "a" "````" "b")))
         (text (notebook-string (list c))))
    (is (search "`````output" text))                       ; longer than the 4-backtick line inside it
    (is (search "````lisp" text))
    (let ((back (parse-notebook text)))
      (is-equal 1 (length back))
      (is-equal src (nbc-source (car back)))
      (is-equal (nbc-output c) (nbc-output (car back))))
    ;; a fenced block inside commentary (even one holding a lisp fence) is left alone
    (let ((cells (parse-notebook (%nbt-lines "````markdown" "```lisp" "(no)" "```" "````" "" "```lisp" "(yes)" "```"))))
      (is-equal '(:markdown :code) (%nbt-kinds cells))
      (is-equal "(yes)" (nbc-source (second cells))))))

(deftest notebook-odd-input
  ;; an unterminated fence runs to the end of the file
  (let ((cells (parse-notebook (%nbt-lines "text" "```lisp" "(a)" "(b)"))))
    (is-equal '(:markdown :code) (%nbt-kinds cells))
    (is-equal (%nbt-lines "(a)" "(b)") (nbc-source (second cells))))
  ;; CR LF line ends
  (let ((cells (parse-notebook (format nil "# T~C~C~C~C```lisp~C~C(a)~C~C```~C~C" #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline #\Return #\Newline))))
    (is-equal '(:markdown :code) (%nbt-kinds cells))
    (is-equal "(a)" (nbc-source (second cells))))
  ;; inline triple backticks are not a fence; an empty cell and an empty output survive
  (let ((cells (parse-notebook (%nbt-lines "use ```code``` inline" "" "```lisp" "```" "" "```output" "```"))))
    (is-equal '(:markdown :code) (%nbt-kinds cells))
    (is-equal "" (nbc-source (second cells)))
    (is-equal "" (nbc-output (second cells))))
  ;; unknown languages cannot be made into cells
  (is-equal :error (handler-case (make-code-cell "x" "python") (error () :error))))

(deftest notebook-utf8-and-files
  (let* ((cells (list (make-markdown-cell (%nbt-lines "# Caf" "" "naïve text"))
                      (make-code-cell "(princ \"λ\")" "lisp" "λ")))
         (path (test-tmp "notebook-format-test.md")))
    (write-notebook path cells)
    (let ((back (read-notebook path)))
      (is-equal (notebook-string cells) (notebook-string back))
      (is-equal "λ" (nbc-output (second back)))
      (is-equal "Caf" (notebook-title back)))
    (write-notebook path nil)
    (is-equal nil (read-notebook path))
    (ignore-errors (delete-file path))))
