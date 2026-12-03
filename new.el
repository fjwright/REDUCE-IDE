(defun reduce--insert-block-or-group (block nosplit)
  "Insert and indent the appropriate “OPEN … CLOSE” structure.
Leave point immediately before “ CLOSE”.  If the mark is transient and
active then enclose the region; otherwise leave the mark at the
insertion point inside the structure.  If NOSPLIT is non-nil then put
“OPEN” and “CLOSE” on the same line."
  (let (region-beginning
        region-end
        inline             ; text before and after -- introduce later?
        start finish-marker)
    (when (and transient-mark-mode mark-active)
      (setq region-beginning (region-beginning) ; doesn't move, number OK
            region-end (copy-marker (region-end)))) ; moves, must be marker

    (when region-beginning (goto-char region-beginning))

    ;; Space before OPEN:
    (when (not (looking-back "^[ \t]*" (pos-bol)))
      (just-one-space))
    ;; Insert OPEN:
    (unless nosplit (setq start (point)))
    (if block
        (progn
          (insert "begin scalar ")
          (setq finish-marker (point-marker))
          (insert ?\;))
      (insert "<<"))
    ;; Space after OPEN:
    (if nosplit (insert ?\s) (newline))

    (if region-end
        ;; Wrap content, leave point after:
        (progn (goto-char region-end)
               (set-marker region-end nil)
               (when nosplit
                 ;; Avoid trailing blank line:
                 (delete-horizontal-space)
                 (when (bolp) (delete-char -1)))
               (unless block (setq finish-marker (point-marker))))
      (unless block (setq finish-marker (point-marker)))
      ;; Blank line for content, leave point before:
      (unless nosplit (newline)))

    ;; Space before CLOSE:
    (if nosplit
        (insert ?\s)
      ;; Newline only if necessary:
      (delete-horizontal-space)
      (unless (bolp) (newline)))
    ;; Insert CLOSE:
    (insert (if block "end" ">>"))
    ;; Space after CLOSE:
    (if nosplit
        (when (looking-at "\\s *\\(?:\\w\\|\\s_\\)") ; identifier
          (just-one-space))
      ;; Put a trailing "else" onto the same line:
      (if (looking-at "\\(\\(?:\\s *\n\\)+\\s *\\)else")
          (progn
            (replace-match "" nil nil nil 1)
            (insert ?\s))
       (unless (looking-at "\\s *$")
        (newline))))
    ;; Indent split structure *without* stripping trailing white space
    ;; from lines:
    (unless nosplit
      (set-marker-insertion-type finish-marker t)
      (reduce-indent-region start (point) t))
    ;; Set point
    (goto-char finish-marker)
    (set-marker finish-marker nil)))
