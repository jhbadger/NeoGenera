;;;; 30-nb-batch.lisp -- running a notebook without a screen: run every cell, save the results, export HTML or PDF.
;;;;
;;;; RUN-NOTEBOOK is what knitting is to an R Markdown file.  From a shell:
;;;;
;;;;     neogenera --no-toplevel --eval '(exit (if (run-notebook "report.md" :export (list "html" "pdf")) 0 1))'
;;;;
;;;; runs the notebook's cells in order in a fresh package, evaluates the inline expressions of its commentary, writes the results
;;;; back to report.md (with its pictures in report_files/) and writes report.html and report.pdf beside it.  The exit status says
;;;; whether every cell ran.  From the Listener, :run-notebook report.md html pdf does the same.

(in-package :cl)

(defun run-notebook (path &key (save t) export (quiet nil))
  "Run the notebook file PATH without a window: every code cell in order (those with eval=false are skipped), then the inline
expressions of the commentary.  With SAVE (the default) the notebook is written back with its results; EXPORT is a format or a list
of formats (\"html\", \"pdf\", or a language to tangle: see EXPORT-NOTEBOOK) written next to it when every cell ran.  Prints what it
did unless QUIET.  Returns (values T list-of-files) when all ran, or (values NIL message) naming the first cell that failed and its
error; a failed notebook is still saved (with the error in the cell's result) but nothing is exported."
  (unless (probe-file path) (error "There is no notebook file ~A" path))
  (let* ((wm (make-wm 40 110)) (nb (open-notebook wm path)) (ran (let ((*graphs-as-pictures* t)) (nb-run-all nb))) (files nil))
    (flet ((say (fmt &rest args) (unless quiet (apply #'format t fmt args) (terpri))))
      (when save (nb-save nb path) (push path files))
      (if ran
          (progn
            (dolist (fmt (if (listp export) export (list export)))
              (push (export-notebook (nb-cell-list nb) path fmt) files))
            (say "~A: ran ~D cell~:P~{, wrote ~A~}" path ran (reverse files))
            (values t (reverse files)))
          (let* ((bad (position :error (nb-cells nb) :key #'nbx-state))
                 (msg (if bad (format nil "cell ~D failed: ~A" (+ bad 1) (%nb-obuf-text (nbx-obuf (nth bad (nb-cells nb))))) "a cell failed")))
            (say "~A: ~A" path msg)
            (values nil msg))))))

(define-command (run-notebook :documentation "Run all cells of a notebook file and export it: :run-notebook FILE [html|pdf]")
    ((file pathname :prompt "Notebook file") (format word :default "html"))
  (multiple-value-bind (ok info) (run-notebook file :export format)
    (declare (ignore info))
    (unless ok (format t "~&The notebook did not run to the end.~%"))))
