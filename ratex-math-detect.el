;;; ratex-math-detect.el --- Math fragment detection -*- lexical-binding: t; -*-

(require 'seq)
(require 'subr-x)

(defun ratex--build-fragment (beg end fixed-delim-len)
  "Extract fragment details between BEG and END using FIXED-DELIM-LEN."
  (let ((c-beg (+ beg (or fixed-delim-len 0)))
        (c-end (- end (or fixed-delim-len 0))))
    `((begin . ,beg)
      (end . ,end)
      (content . ,(buffer-substring-no-properties c-beg c-end))
      (open . ,(if fixed-delim-len (buffer-substring-no-properties beg c-beg) ""))
      (close . ,(if fixed-delim-len (buffer-substring-no-properties c-end end) "")))))

(defun ratex--scan-string ()
  "Advance past a single-line double-quoted string, or restore point."
  (let ((start (point))
        (line-end (line-end-position))
        closed)
    (forward-char 1)
    (while (and (< (point) line-end) (not closed))
      (skip-chars-forward "^\"\\\\\n" line-end)
      (pcase (char-after)
        (?\" (forward-char 1) (setq closed t))
        (?\\ (goto-char (min line-end (+ (point) 2))))))
    (or closed (progn (goto-char start) nil))))

(defun ratex--scan-until (beg open-len close-re &optional nested-re para-bound)
  "Scan from after BEG until CLOSE-RE using OPEN-LEN, NESTED-RE, PARA-BOUND."
  (let ((paren-depth 0)
        found)
    (while (and (not (eobp)) (not found))
      (cond
       ((looking-at close-re)
        (goto-char (match-end 0))
        (setq found (ratex--build-fragment beg (point) open-len)))
       ((and para-bound (looking-at "\n[ \t]*\n"))
        (goto-char (point-max)))
       ((and nested-re (looking-at nested-re))
        (let ((inner-beg (point)))
          (goto-char (match-end 0))
          (unless (ratex--scan-until inner-beg nil close-re nested-re)
            (goto-char (point-max)))))
       ((eq (char-after) ?\\)
        (forward-char (min 2 (- (point-max) (point)))))
       ((eq (char-after) ?\")
        (or (ratex--scan-string) (forward-char 1)))
       ((eq (char-after) ?\()
        (setq paren-depth (1+ paren-depth))
        (forward-char 1))
       ((eq (char-after) ?\))
        (if (> paren-depth 0)
            (progn
              (setq paren-depth (1- paren-depth))
              (forward-char 1))
          (goto-char (point-max))))
       ((zerop (skip-chars-forward "^$\\\\\"()\n"))
        (forward-char 1))))
    (or found (progn (goto-char beg) nil))))

(defun ratex--scan-fragment ()
  "Scan a math fragment at point, returning an alist or nil."
  (cond
   ((eq (char-after) ?$)
    (let* ((d (if (eq (char-after (1+ (point))) ?$) "$$" "$"))
           (len (length d)))
      (ratex--scan-until (prog1 (point) (forward-char len))
                         len (regexp-quote d) nil t)))
   ((looking-at "\\\\\\([(\[]\\)")
    (let ((close (if (string= (match-string 1) "(") "\\)" "\\]")))
      (ratex--scan-until (prog1 (point) (goto-char (match-end 0)))
                         2 (regexp-quote close))))
   ((looking-at "\\\\begin{\\([a-zA-Z0-9*]+\\)}")
    (let ((env (regexp-quote (match-string 1))))
      (ratex--scan-until (prog1 (point) (goto-char (match-end 0)))
                         nil (concat "\\\\end{" env "}") (concat "\\\\begin{" env "}"))))))

(defun ratex-fragments-in-buffer (&optional beg end)
  "Return all math fragments between BEG and END."
  (let ((beg (or beg (point-min)))
        (end (or end (point-max)))
        fragments)
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (skip-chars-forward "^$\\\\\"" end)
        (when (< (point) end)
          (cond
           ((eq (char-after) ?\")
            (or (ratex--scan-string) (forward-char 1)))
           ((if-let* ((frag (ratex--scan-fragment)))
                (push frag fragments)))
           ((eq (char-after) ?\\)
            (forward-char (min 2 (- (point-max) (point)))))
           (t
            (forward-char (if (eq (char-after (1+ (point))) ?$) 2 1)))))))
    (nreverse fragments)))

(defun ratex-fragment-at-point ()
  "Return the math fragment around point as an alist."
  (let ((pos (point)))
    (seq-find (lambda (f)
                (and (<= (alist-get 'begin f) pos)
                     (< pos (alist-get 'end f))))
              (ratex-fragments-in-buffer (max (point-min) (- pos 2000))
                                         (min (point-max) (+ pos 2000))))))

(provide 'ratex-math-detect)
