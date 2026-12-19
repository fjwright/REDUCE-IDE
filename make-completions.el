;; Scrape "doc/manual/appenda.tex" for reserved identifiers to use as
;; completions.

(defconst reduce--completions-source-filename
  "../reduce-algebra-code/doc/manual/appenda.tex"
  "Location of REDUCE documentation file \"doc/manual/appenda.tex\".")

(defconst reduce--completions-filename "reduce-completions.el"
  "Location of the file to store the completion list.")

(defun make-completions ()
  "Scrape `reduce--completions-source-filename' for a list of reserved
identifiers to use as completions, and write it to
`reduce--completions-filename'."
  (interactive)
  (let (completions)
    (with-temp-buffer
      (insert-file-contents reduce--completions-source-filename)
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
