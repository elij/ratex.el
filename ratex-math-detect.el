;;; ratex-math-detect.el --- Math fragment detection -*- lexical-binding: t; -*-

;;; Commentary:

;; Delimiter-aware math fragment scanner supporting inline/display TeX math
;; delimiters and environments while preventing fragments from crossing
;; symmetric quoted blocks or asymmetric paired blocks.

;;; Code:

(require 'seq)
(require 'subr-x)

(defconst ratex--quoted-delimiters
  '((?\" :escape t :para-bound t)
    (?\' :escape t :para-bound t :word-boundary t)
    (?\` :escape nil :para-bound t :repeatable t))
  "Alist of symmetric quoted block delimiters (same open and close char).
Each entry has the form `(CHAR . PLIST)' supporting `:escape',
`:para-bound', `:word-boundary', and `:repeatable'.")

(defconst ratex--paired-delimiters
  '((?\( . ?\))
    (?\[ . ?\])
    (?\{ . ?\})
    (?\u201c . ?\u201d)
    (?\u2018 . ?\u2019)
    (?\u00ab . ?\u00bb))
  "Alist of asymmetric paired block delimiters `(OPEN-CHAR . CLOSE-CHAR)'.")

(defconst ratex--paired-closers
  (mapcar #'cdr ratex--paired-delimiters)
  "List of closing characters for `ratex--paired-delimiters'.")

(defun ratex--negated-skip-chars (chars)
  "Return a `skip-chars-forward' negated class string excluding CHARS."
  (let ((has-rbracket (memq ?\] chars))
        (has-dash (memq ?- chars))
        rest)
    (dolist (ch chars)
      (unless (memq ch '(?\] ?-))
        (push (if (eq ch ?\\) "\\\\" (char-to-string ch)) rest)))
    (concat "^"
            (when has-rbracket "]")
            (apply #'concat (nreverse rest))
            (when has-dash "-"))))

(defconst ratex--scan-skip-chars
  (ratex--negated-skip-chars
   (append '(?$ ?\\ ?\n)
           (mapcar #'car ratex--quoted-delimiters)
           (mapcar #'car ratex--paired-delimiters)
           ratex--paired-closers))
  "Negated character class skipped during buffer and fragment scanning.")

(defun ratex--build-fragment (beg end fixed-delim-len)
  "Extract fragment details between BEG and END using FIXED-DELIM-LEN."
  (let ((c-beg (+ beg (or fixed-delim-len 0)))
        (c-end (- end (or fixed-delim-len 0))))
    `((begin . ,beg)
      (end . ,end)
      (content . ,(buffer-substring-no-properties c-beg c-end))
      (open . ,(if fixed-delim-len (buffer-substring-no-properties beg c-beg) ""))
      (close . ,(if fixed-delim-len (buffer-substring-no-properties c-end end) "")))))

(defun ratex--word-char-before-p ()
  "Return non-nil if the character before point is alphanumeric or underscore."
  (and (not (bobp))
       (save-excursion
         (backward-char 1)
         (looking-at-p "[[:alnum:]_]"))))

(defun ratex--word-char-after-p (&optional pos)
  "Return non-nil if the character at POS (or point) is alphanumeric or `_'."
  (let ((p (or pos (point))))
    (and (< p (point-max))
         (save-excursion
           (goto-char p)
           (looking-at-p "[[:alnum:]_]")))))

(defun ratex--scan-quoted (spec &optional limit)
  "Advance past a symmetric quoted block matching SPEC up to LIMIT.
Return non-nil if a matching closing delimiter was found, otherwise
restore point and return nil."
  (let* ((ch (car spec))
         (plist (cdr spec))
         (escape (plist-get plist :escape))
         (para-bound (plist-get plist :para-bound))
         (word-boundary (plist-get plist :word-boundary))
         (repeatable (plist-get plist :repeatable))
         (start (point))
         (bound (or limit (point-max))))
    (if (and word-boundary (ratex--word-char-before-p))
        nil
      (let* ((run-len (if repeatable
                          (skip-chars-forward (char-to-string ch) bound)
                        (progn (forward-char 1) 1)))
             (fenced (and repeatable
                          (>= run-len 3)
                          (save-excursion
                            (goto-char start)
                            (skip-chars-backward " \t")
                            (bolp))))
             (eff-para (and para-bound (not fenced)))
             (stop-chars (ratex--negated-skip-chars
                          (delq nil (list ch
                                          (when escape ?\\)
                                          (when eff-para ?\n)))))
             closed
             aborted)
        (while (and (< (point) bound) (not closed) (not aborted))
          (skip-chars-forward stop-chars bound)
          (when (< (point) bound)
            (let ((cur (char-after)))
              (cond
               ((and escape (eq cur ?\\))
                (forward-char (min 2 (- bound (point)))))
               ((and eff-para (eq cur ?\n))
                (if (looking-at "\n[ \t]*\n")
                    (setq aborted t)
                  (forward-char 1)))
               ((eq cur ch)
                (cond
                 (repeatable
                  (let ((close-len (skip-chars-forward (char-to-string ch) bound)))
                    (when (= close-len run-len)
                      (setq closed t))))
                 ((and word-boundary
                       (ratex--word-char-before-p)
                       (ratex--word-char-after-p (1+ (point))))
                  (forward-char 1))
                 (t
                  (forward-char 1)
                  (setq closed t))))
               (t
                (forward-char 1))))))
        (or closed (progn (goto-char start) nil))))))

(defun ratex--paired-close-matches-p (close-char expected-close)
  "Return non-nil when CLOSE-CHAR closes EXPECTED-CLOSE inside math.
Treats `)' and `]' as cross-compatible for half-open intervals."
  (or (eq close-char expected-close)
      (and (eq close-char ?\)) (eq expected-close ?\]))
      (and (eq close-char ?\]) (eq expected-close ?\)))))

(defun ratex--valid-single-dollar-close-p (match-beg match-end open-has-space)
  "Return non-nil if single `$' at MATCH-BEG..MATCH-END can close math.
OPEN-HAS-SPACE is non-nil when the opening `$' was followed by space."
  (and (not (ratex--word-char-after-p match-end))
       (or open-has-space
           (not (and (> match-beg (point-min))
                     (memq (char-before match-beg) '(?\s ?\t ?\n)))))))

(defun ratex--closes-ahead-p (close-char pos &optional para-bound)
  "Return non-nil if CLOSE-CHAR closes its matching opener after POS.
When PARA-BOUND is non-nil, stop searching at a blank line."
  (let* ((open-char (car (rassq close-char ratex--paired-delimiters)))
         (stop-chars (ratex--negated-skip-chars
                      (delq nil (list open-char close-char ?\\
                                      (when para-bound ?\n)))))
         (depth 1)
         found
         aborted)
    (save-excursion
      (goto-char pos)
      (while (and (not (eobp)) (not found) (not aborted))
        (skip-chars-forward stop-chars)
        (unless (eobp)
          (let ((cur (char-after)))
            (cond
             ((eq cur ?\\)
              (forward-char (min 2 (- (point-max) (point)))))
             ((and para-bound (eq cur ?\n))
              (if (looking-at "\n[ \t]*\n")
                  (setq aborted t)
                (forward-char 1)))
             ((and open-char (eq cur open-char))
              (setq depth (1+ depth))
              (forward-char 1))
             ((eq cur close-char)
              (setq depth (1- depth))
              (if (zerop depth)
                  (setq found t)
                (forward-char 1)))
             (t
              (forward-char 1)))))))
    found))

(defun ratex--scan-until (beg open-len close-re &optional nested-re para-bound enclosing-stack single-dollar)
  "Scan from after BEG until CLOSE-RE using OPEN-LEN and NESTED-RE.
When PARA-BOUND is non-nil, abort on blank lines.  ENCLOSING-STACK lists
closing delimiters of paired blocks open outside BEG that must not be
crossed.  SINGLE-DOLLAR enables single-`$' closing boundary checks."
  (let ((local-stack nil)
        (open-has-space (and single-dollar
                             (< (point) (point-max))
                             (memq (char-after) '(?\s ?\t))))
        found
        aborted)
    (while (and (not (eobp)) (not found) (not aborted))
      (let ((ch (char-after)))
        (cond
         ((looking-at close-re)
          (let ((m-beg (match-beginning 0))
                (m-end (match-end 0)))
            (cond
             ((and local-stack
                   (ratex--closes-ahead-p (car local-stack) m-end t))
              (setq aborted t))
             ((and single-dollar
                   (not (ratex--valid-single-dollar-close-p
                         m-beg m-end open-has-space)))
              (setq aborted t))
             (t
              (goto-char m-end)
              (setq found (ratex--build-fragment beg (point) open-len))))))
         ((and para-bound (looking-at "\n[ \t]*\n"))
          (setq aborted t))
         ((and nested-re (looking-at nested-re))
          (let ((inner-beg (point)))
            (goto-char (match-end 0))
            (unless (ratex--scan-until inner-beg nil close-re nested-re nil enclosing-stack)
              (setq aborted t))))
         ((eq ch ?\\)
          (if (looking-at "\\\\\\(?:left\\|right\\)[ \t]*\\(?:\\\\[{}|]\\|[][().|]\\)")
              (goto-char (match-end 0))
            (forward-char (min 2 (- (point-max) (point))))))
         ((when-let* ((qspec (assq ch ratex--quoted-delimiters)))
            (unless (ratex--scan-quoted qspec)
              (if (plist-get (cdr qspec) :repeatable)
                  (skip-chars-forward (char-to-string ch))
                (forward-char 1)))
            t))
         ((when-let* ((pair (assq ch ratex--paired-delimiters)))
            (push (cdr pair) local-stack)
            (forward-char 1)
            t))
         ((memq ch ratex--paired-closers)
          (cond
           ((and local-stack (ratex--paired-close-matches-p ch (car local-stack)))
            (pop local-stack)
            (forward-char 1))
           ((memq ch enclosing-stack)
            (setq aborted t))
           ((memq ch local-stack)
            (setq local-stack (cdr (memq ch local-stack)))
            (forward-char 1))
           (t
            (forward-char 1))))
         ((zerop (skip-chars-forward ratex--scan-skip-chars))
          (forward-char 1)))))
    (or found (progn (goto-char beg) nil))))

(defun ratex--scan-fragment (&optional enclosing-stack)
  "Scan a math fragment at point with ENCLOSING-STACK, returning an alist or nil."
  (cond
   ((eq (char-after) ?$)
    (let* ((double-p (eq (char-after (1+ (point))) ?$))
           (d (if double-p "$$" "$"))
           (len (length d)))
      (ratex--scan-until (prog1 (point) (forward-char len))
                         len (regexp-quote d) nil t enclosing-stack (not double-p))))
   ((looking-at "\\\\\\([(\[]\\)")
    (let ((close (if (string= (match-string 1) "(") "\\)" "\\]")))
      (ratex--scan-until (prog1 (point) (goto-char (match-end 0)))
                         2 (regexp-quote close) nil nil enclosing-stack)))
   ((looking-at "\\\\begin{\\([a-zA-Z0-9*]+\\)}")
    (let ((env (regexp-quote (match-string 1))))
      (ratex--scan-until (prog1 (point) (goto-char (match-end 0)))
                         nil (concat "\\\\end{" env "}")
                         (concat "\\\\begin{" env "}")
                         nil enclosing-stack)))))

(defun ratex-fragments-in-buffer (&optional beg end)
  "Return all math fragments between BEG and END."
  (let ((beg (or beg (point-min)))
        (end (or end (point-max)))
        enclosing-stack
        fragments)
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (skip-chars-forward ratex--scan-skip-chars end)
        (when (< (point) end)
          (let ((ch (char-after)))
            (cond
             ((eq ch ?\n)
              (if (looking-at "\n[ \t]*\n")
                  (progn
                    (setq enclosing-stack nil)
                    (goto-char (min end (match-end 0))))
                (forward-char 1)))
             ((when-let* ((qspec (assq ch ratex--quoted-delimiters)))
                (unless (ratex--scan-quoted qspec end)
                  (if (plist-get (cdr qspec) :repeatable)
                      (skip-chars-forward (char-to-string ch) end)
                    (forward-char 1)))
                t))
             ((when-let* ((pair (assq ch ratex--paired-delimiters)))
                (push (cdr pair) enclosing-stack)
                (forward-char 1)
                t))
             ((memq ch ratex--paired-closers)
              (when (memq ch enclosing-stack)
                (setq enclosing-stack (cdr (memq ch enclosing-stack))))
              (forward-char 1))
             ((if-let* ((frag (ratex--scan-fragment enclosing-stack)))
                  (push frag fragments)))
             ((eq ch ?\\)
              (forward-char (min 2 (- end (point)))))
             (t
              (forward-char (min (if (eq (char-after (1+ (point))) ?$) 2 1)
                                 (- end (point))))))))))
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

;;; ratex-math-detect.el ends here
