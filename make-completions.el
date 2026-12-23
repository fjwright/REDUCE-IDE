;;; make-completions.el  -*- lexical-binding: t; -*-

;;; Scrape the LaTeX source of Appendix A of the REDUCE manual for a
;;; list of reserved identifiers to use as the primary completions
;;; list, and write it to a file in the REDUCE IDE (this) directory.

(defconst reduce--completions-source-filename
  "../reduce-algebra-code/doc/manual/appenda.tex"
  "Location of REDUCE documentation file \"doc/manual/appenda.tex\".")

(defconst reduce--completions-filename "reduce-completions.el"
  "Location of the file to store the completion list.")

(defun make-completions (file)
  "Scrape FILE, `reduce--completions-source-filename' by default, for a
list of reserved identifiers to use as completions, and write it to
`reduce--completions-filename'.
Run this command in the directory containing this file!"
  ;; (interactive "fSource file: ")
  (interactive (list (read-file-name
                      "LaTeX source file: "
                      nil               ; &optional directory
                      nil               ; default
                      t                 ; require-match
                      reduce--completions-source-filename ; initial
                      (lambda (file)                      ; predicate
                        (string-equal (file-name-nondirectory file)
                                      "appenda.tex")))))
  (let (completions)
    (with-temp-buffer
      (insert-file-contents file)
      (while (re-search-forward
              "^\\\\hyperlink{.+?}{\\\\texttt{\\(\
\\(?:!.\\|\\\\_\\|[[:alnum:]]\\)+\
\\)}}" nil t)
        (push
         (string-replace "\\" "" (match-string-no-properties 1))
         completions)))
    (sort completions :in-place t)
    (with-temp-file reduce--completions-filename
      (print completions (current-buffer)))))

;;; make-completions.el ends here
