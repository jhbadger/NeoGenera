;;;; notebook-workflow-tests.lisp -- running some of the cells, splitting, joining and copying cells, timing, and stopping a cell.
;;;; Uses %nbw-open (notebook-window-tests.lisp).

(in-package :cl)

(defun %nbwf-cmd (nb name) (funcall (get name 'nb-command) nb))
(defun %nbwf-states (nb) (mapcar #'nbx-state (nb-cells nb)))
(defun %nbwf-sources (nb) (mapcar (lambda (x) (nb-sync x) (nbc-source (nbx-cell x))) (nb-cells nb)))
(defun %nbwf-text (nb) (%nb-message nb "") (ed-message (nb-ned nb)))

(defparameter *nbwf-three*
  (join-lines (list "```lisp" "(setq nbwf-a 1)" "```" "" "```lisp" "(setq nbwf-b (+ nbwf-a 1))" "```" "" "```lisp" "(setq nbwf-c (+ nbwf-b 1))" "```")))

(deftest notebook-run-below-and-above
  (multiple-value-bind (wm nb) (%nbw-open *nbwf-three*)
    (declare (ignore wm))
    (nb-run-cell nb 0)                                                              ; the first cell defines what the others use
    (let ((first-count (nbx-count (nth 0 (nb-cells nb)))))
      (nb-select nb 1)
      (%nbwf-cmd nb 'nb-run-below)
      (is-equal '(:ok :ok :ok) (%nbwf-states nb))
      (is (search "Ran from here to the end: 2 cells" (ed-message (nb-ned nb))))
      (is-equal 3 nbwf-c)
      (is-equal first-count (nbx-count (nth 0 (nb-cells nb)))))                     ; the cell above was not run again
    ;; the cells above
    (nb-select nb 2)
    (let ((last-count (nbx-count (nth 2 (nb-cells nb)))))
      (%nbwf-cmd nb 'nb-run-above)
      (is (search "Ran the cells above: 2 cells" (ed-message (nb-ned nb))))
      (is-equal last-count (nbx-count (nth 2 (nb-cells nb)))))))

(deftest notebook-run-out-of-date
  (multiple-value-bind (wm nb) (%nbw-open *nbwf-three*)
    (declare (ignore wm))
    (%nbwf-cmd nb 'nb-run-out-of-date)                                              ; nothing has been run: everything is out of date
    (is-equal '(:ok :ok :ok) (%nbwf-states nb))
    (is (search "Brought up to date: 3 cells" (ed-message (nb-ned nb))))
    (let ((counts (mapcar #'nbx-count (nb-cells nb))))
      (%nbwf-cmd nb 'nb-run-out-of-date)                                            ; now nothing is
      (is (search "Every result is up to date" (ed-message (nb-ned nb))))
      (is-equal counts (mapcar #'nbx-count (nb-cells nb)))
      ;; edit the middle cell: it runs, and so do the cells after it (their inputs may have changed), but not the one before
      (buffer-set-text (nbx-buffer (nth 1 (nb-cells nb))) "(setq nbwf-b 10)")
      (%nbwf-cmd nb 'nb-run-out-of-date)
      (is-equal (first counts) (nbx-count (nth 0 (nb-cells nb))))
      (is (> (nbx-count (nth 1 (nb-cells nb))) (second counts)))
      (is (> (nbx-count (nth 2 (nb-cells nb))) (third counts)))
      (is-equal 11 nbwf-c))
    ;; a failing cell stops the run, and is run again the next time
    (buffer-set-text (nbx-buffer (nth 1 (nb-cells nb))) "(error \"boom\")")
    (%nbwf-cmd nb 'nb-run-out-of-date)
    (is-equal :error (nbx-state (nth 1 (nb-cells nb))))
    (is (search "Stopped at an error in cell 2" (ed-message (nb-ned nb))))
    (is-equal 1 (nb-active nb))
    (is-equal :stale (nbx-state (nth 2 (nb-cells nb))))                             ; not run: it was marked stale and the run stopped
    (let ((before (nbx-count (nth 1 (nb-cells nb)))))
      (%nbwf-cmd nb 'nb-run-out-of-date)
      (is (> (nbx-count (nth 1 (nb-cells nb))) before)))))

(deftest notebook-split-join-duplicate
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp name=pair" "(+ 1 2)" "" "(+ 3 4)" "```" "" "Some text.")))
    (declare (ignore wm))
    (let ((x (nb-active-cell nb)))
      (goto-offset (nbx-buffer x) (+ 1 (length "(+ 1 2)") 1))                      ; the start of the second form
      (%nbwf-cmd nb 'nb-split-cell)
      (is-equal '("(+ 1 2)" "(+ 3 4)" "Some text.") (%nbwf-sources nb))
      (is-equal "pair" (nb-cell-name (nbx-cell (nth 0 (nb-cells nb)))))                 ; the name stays with the first part
      (is-equal nil (nb-cell-name (nbx-cell (nth 1 (nb-cells nb)))))
      (is-equal 1 (nb-active nb))
      ;; joined again: a blank line between
      (nb-select nb 0)
      (%nbwf-cmd nb 'nb-join-with-next)
      (is-equal (list (format nil "(+ 1 2)~%~%(+ 3 4)") "Some text.") (%nbwf-sources nb))
      (is-equal "pair" (nb-cell-name (nbx-cell (nth 0 (nb-cells nb)))))
      ;; a code cell and a commentary cell are not joined; nor is the last cell joined with anything
      (%nbwf-cmd nb 'nb-join-with-next)
      (is-equal 2 (length (nb-cells nb)))
      (is (search "same kind and language" (ed-message (nb-ned nb))))
      (nb-select nb 1)
      (%nbwf-cmd nb 'nb-join-with-next)
      (is (search "last cell" (ed-message (nb-ned nb))))
      ;; a copy goes below, with no name and no result
      (nb-select nb 0)
      (nb-run-cell nb 0)
      (%nbwf-cmd nb 'nb-duplicate-cell)
      (is-equal 3 (length (nb-cells nb)))
      (is-equal (nbc-source (nbx-cell (nth 0 (nb-cells nb)))) (nbc-source (nbx-cell (nth 1 (nb-cells nb)))))
      (is-equal nil (nb-cell-name (nbx-cell (nth 1 (nb-cells nb)))))
      (is-equal nil (nbx-state (nth 1 (nb-cells nb))))
      (is-equal 1 (nb-active nb)))
    ;; nothing to split when one side would be empty
    (let ((x (nb-active-cell nb)))
      (goto-offset (nbx-buffer x) 0)
      (is-equal nil (nb-split-cell-at nb (nb-active nb) 0))
      (is-equal nil (nb-split-cell-at nb (nb-active nb) 100000))
      (%nbwf-cmd nb 'nb-split-cell)
      (is (search "both sides" (ed-message (nb-ned nb)))))
    ;; commentary cells split and join too, and keep their kind
    (nb-select nb 2)
    (let ((x (nb-active-cell nb)))
      (goto-offset (nbx-buffer x) 5)
      (%nbwf-cmd nb 'nb-split-cell)
      (is-equal '("Some" "text.") (last (%nbwf-sources nb) 2))
      (is (every (lambda (x) (eq :markdown (nbc-kind (nbx-cell x)))) (last (nb-cells nb) 2))))))

(deftest notebook-cell-timing
  (is-equal "" (%nb-seconds-text nil))
  (is-equal "<10 ms" (%nb-seconds-text 0.001))
  (is-equal "250 ms" (%nb-seconds-text 0.25))
  (is-equal "2.5 s" (%nb-seconds-text 2.5))
  (is-equal "250 s" (%nb-seconds-text 250.0))
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(+ 1 2)" "```")))
    (let ((x (car (nb-cells nb))))
      (is-equal nil (nbx-elapsed x))
      (is (not (search " ms" (%nb-header-text x 0))))
      (nb-run-cell nb 0)
      (is (realp (nbx-elapsed x)))
      (is (or (search " ms" (%nb-header-text x 0)) (search " s" (%nb-header-text x 0))))
      (wm-draw wm)
      (is (or (%nbw-has wm "ms") (%nbw-has wm " s")))
      (%nb-clear x)
      (is-equal nil (nbx-elapsed x)))))

(deftest notebook-stop-a-cell
  ;; a cell that never ends is stopped from outside, as the watcher does when C-g is typed: it ends as an error, and the notebook goes on
  (multiple-value-bind (wm nb) (%nbw-open (join-lines (list "```lisp" "(loop)" "```" "" "```lisp" "(+ 20 22)" "```")))
    (declare (ignore wm))
    (is-equal nil (nb-stop))                                                        ; nothing is running
    (let ((stopper (process-run-function "test stopper" (lambda () (dotimes (i 40) (process-sleep 0.15) (nb-stop))))))
      (unwind-protect
           (let ((state (nb-run-cell nb 0)))
             (is-equal :error state)
             (is (search "Interrupted" (%nb-obuf-text (nbx-obuf (nth 0 (nb-cells nb)))))))
        (process-kill stopper)))
    (is-equal nil *nb-run-process*)
    (is-equal :ok (nb-run-cell nb 1))
    (is (search "42" (%nb-obuf-text (nbx-obuf (nth 1 (nb-cells nb))))))
    ;; run all stops at the interrupted cell, like any error
    (let ((stopper (process-run-function "test stopper" (lambda () (dotimes (i 40) (process-sleep 0.15) (nb-stop))))))
      (unwind-protect (progn (nb-run-all nb) (is (search "Stopped at an error in cell 1" (ed-message (nb-ned nb)))))
        (process-kill stopper)))))
