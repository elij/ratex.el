;;; ratex-math-detect.el --- Math fragment detection -*- lexical-binding: t; -*-

;;; Commentary:

;; Three-layer math fragment detector supporting `$...$', `$$...$$',
;; `\(...\)', `\[...\]', and `\begin{ENV}...\end{ENV}' across LaTeX,
;; Org, Markdown, gptel, and generic text buffers.
;;
;; Layer 1: Mode-aware block, line, and command exclusion pass producing
;;          sorted `opaque' and `math-comment' spans plus Org embedded
;;          LaTeX subregions.
;; Layer 2: Coupled outer-scope tracker and strict math-mode lexer with
;;          lazy O(N) environment and bracket match tables.
;; Layer 3: Tick-cached full-buffer fragment vector with O(log M) point
;;          lookup and clamped range filtering.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;;; Customisation

(defcustom ratex-math-environments
  '("math" "displaymath"
    "equation" "equation*"
    "eqnarray" "eqnarray*"
    "align" "align*" "aligned"
    "alignat" "alignat*" "alignedat"
    "flalign" "flalign*"
    "gather" "gather*" "gathered"
    "multline" "multline*"
    "split"
    "cases" "dcases" "rcases"
    "matrix" "pmatrix" "bmatrix" "Bmatrix" "vmatrix" "Vmatrix" "smallmatrix"
    "array" "subarray" "CD"
    "dmath" "dmath*" "empheq")
  "List of LaTeX environment names recognized as math fragments."
  :type '(repeat string)
  :group 'ratex)

(defcustom ratex-opaque-environments
  '("verbatim" "verbatim*" "Verbatim" "BVerbatim" "LVerbatim"
    "lstlisting" "minted" "comment"
    "filecontents" "filecontents*")
  "List of LaTeX environment names whose bodies are opaque to math detection."
  :type '(repeat string)
  :group 'ratex)

(defcustom ratex-detect-in-prog-mode nil
  "Whether to detect math fragments in buffers derived from `prog-mode'.
When nil, math detection returns no fragments in `prog-mode' buffers.
When non-nil, strings and comments are excluded via `syntax-ppss' while
other buffer text is scanned normally."
  :type 'boolean
  :group 'ratex)

;;;; Constants

(defconst ratex--void-html-tags
  '("area" "base" "br" "col" "embed" "hr" "img" "input"
    "link" "meta" "param" "source" "track" "wbr")
  "HTML void element names that do not require a closing tag.")

(defconst ratex--paired-delimiters
  '((?\( . ?\))
    (?\[ . ?\])
    (?\{ . ?\})
    (?\u201c . ?\u201d)
    (?\u2018 . ?\u2019)
    (?\u00ab . ?\u00bb)
    (?\u201e . ?\u201c)
    (?\u201a . ?\u2018)
    (?\uff08 . ?\uff09)
    (?\u3010 . ?\u3011)
    (?\u300c . ?\u300d)
    (?\u300e . ?\u300f)
    (?\u300a . ?\u300b)
    (?\u3008 . ?\u3009)
    (?\u27e8 . ?\u27e9)
    (?\u3014 . ?\u3015))
  "Alist of asymmetric paired structural delimiters `(OPEN-CHAR . CLOSE-CHAR)'.")

(defconst ratex--paired-closers
  (delete-dups (mapcar #'cdr ratex--paired-delimiters))
  "Deduplicated list of closing characters for `ratex--paired-delimiters'.")

(defconst ratex--ambiguous-openers
  '((?\u00bb . ?\u00ab))
  "Secondary openers normally treated as closers unless not on the stack.")

(defconst ratex--sized-delim-re
  (concat "\\\\\\(?:left\\|right\\|middle\\|"
          "[bB]ig\\(?:g\\)?[lrm]?\\)"
          "[ \t]*\\(?:\n[ \t]*\\)?"
          "\\(?:\\\\\\(?:[{}|\\\\]\\|langle\\|rangle\\|lfloor\\|rfloor\\|"
          "lceil\\|rceil\\|lvert\\|rvert\\|lVert\\|rVert\\|vert\\|Vert\\|"
          "backslash\\|[uUdD]p?\\(?:down\\)?arrow\\)\\|"
          "[][()<>|/.]\\)")
  "Regexp matching an atomic LaTeX sized delimiter command and its delimiter.")

(defconst ratex--text-box-re
  (concat "\\\\\\(?:text\\(?:rm\\|it\\|bf\\|sf\\|tt\\|normal\\)?\\|"
          "mbox\\|hbox\\|intertext\\|shortintertext\\|operatorname\\*?\\)"
          "[ \t]*{")
  "Regexp matching LaTeX text box commands inside math.")

(defconst ratex--html-open-tag-re
  (concat "<\\([a-zA-Z][a-zA-Z0-9-]*\\)"
          "\\(?:[ \t\n]+[a-zA-Z_:][-a-zA-Z0-9_:.]*"
          "\\(?:[ \t]*=[ \t]*\\(?:\"[^\"]*\"\\|'[^']*'\\|"
          "[^ \t\n\"'=<>`$\\\\]+\\)\\)?\\)*[ \t\n]*/?>")
  "Strict regexp matching an HTML opening or self-closing tag.")

(defconst ratex--angle-autolink-re
  (concat "<\\(?:[a-zA-Z][a-zA-Z0-9+.-]*://[^ \t\n<>]+\\|"
          "mailto:[^ \t\n<>]+\\|[^ \t\n<>@]+@[^ \t\n<>@]+\\)>")
  "Regexp matching angle-bracketed URL or email autolinks on a single line.")

(defun ratex--negated-skip-chars (chars)
  "Return a `skip-chars-forward' negated class string excluding CHARS."
  (let ((has-rbracket (memq ?\] chars))
        (has-dash (memq ?- chars))
        rest)
    (dolist (ch (delete-dups (copy-sequence chars)))
      (unless (memq ch '(?\] ?-))
        (push (if (eq ch ?\\) "\\\\" (char-to-string ch)) rest)))
    (concat "^"
            (when has-rbracket "]")
            (apply #'concat (nreverse rest))
            (when has-dash "-"))))

(defconst ratex--outer-skip-chars
  (ratex--negated-skip-chars
   (append '(?$ ?\\ ?\n ?\" ?\' ?\` ?~ ?< ?> ?|)
           (mapcar #'car ratex--paired-delimiters)
           ratex--paired-closers))
  "Negated character class skipped during non-Org outer scanning.")

(defconst ratex--outer-skip-chars-org
  (ratex--negated-skip-chars
   (append '(?$ ?\\ ?\n ?\" ?\' ?\` ?~ ?= ?: ?s ?< ?> ?|)
           (mapcar #'car ratex--paired-delimiters)
           ratex--paired-closers))
  "Negated character class skipped during Org outer scanning.")

(defconst ratex--math-skip-chars
  (ratex--negated-skip-chars
   (append '(?$ ?\\ ?\n ?% ?\" ?\' ?\` ?, ?\; ?< ?> ?|)
           (mapcar #'car ratex--paired-delimiters)
           ratex--paired-closers))
  "Negated character class skipped during math-mode scanning.")

;;;; Helpers

(defun ratex--mode-kind ()
  "Classify the current buffer major mode into a parser profile symbol."
  (cond
   ((derived-mode-p 'org-mode) 'org)
   ((derived-mode-p 'latex-mode 'LaTeX-mode 'tex-mode 'TeX-mode) 'latex)
   ((derived-mode-p 'markdown-mode 'markdown-ts-mode 'gfm-mode 'gptel-mode) 'markdown)
   ((derived-mode-p 'prog-mode) 'prog)
   (t 'generic)))

(defsubst ratex--ascii-alnum-p (ch)
  "Return non-nil if CH is an ASCII letter or digit."
  (and ch
       (or (and (>= ch ?a) (<= ch ?z))
           (and (>= ch ?A) (<= ch ?Z))
           (and (>= ch ?0) (<= ch ?9)))))

(defsubst ratex--ascii-digit-p (ch)
  "Return non-nil if CH is an ASCII digit."
  (and ch (>= ch ?0) (<= ch ?9)))

(defsubst ratex--ascii-ident-start-p (ch)
  "Return non-nil if CH is an ASCII letter or underscore."
  (and ch
       (or (and (>= ch ?a) (<= ch ?z))
           (and (>= ch ?A) (<= ch ?Z))
           (= ch ?_))))

(defsubst ratex--ws-p (ch)
  "Return non-nil if CH is horizontal or vertical whitespace."
  (memq ch '(?\s ?\t ?\n ?\r)))

(defun ratex--alnum-before-p (pos)
  "Return non-nil if the character before POS matches `[[:alnum:]]'."
  (and (> pos (point-min))
       (save-excursion
         (goto-char (1- pos))
         (looking-at-p "[[:alnum:]]"))))

(defun ratex--alnum-at-p (pos)
  "Return non-nil if the character at POS matches `[[:alnum:]]'."
  (and (< pos (point-max))
       (save-excursion
         (goto-char pos)
         (looking-at-p "[[:alnum:]]"))))

;; Each outer-stack entry has the form (TOKEN . PARA-ID).

(defun ratex--outer-has-p (token outer-stack)
  "Return the first entry matching TOKEN in OUTER-STACK, or nil."
  (assoc token outer-stack))

(defun ratex--outer-has-same-para-p (token para-id outer-stack)
  "Return non-nil if TOKEN is in OUTER-STACK from paragraph PARA-ID."
  (let ((entry (assoc token outer-stack)))
    (and entry (= (cdr entry) para-id))))

(defun ratex--outer-remove-first (token outer-stack)
  "Return OUTER-STACK without the first entry matching TOKEN."
  (let ((prefix nil)
        (cur outer-stack)
        (found nil))
    (while (and cur (not found))
      (if (equal (caar cur) token)
          (setq found t cur (cdr cur))
        (push (car cur) prefix)
        (setq cur (cdr cur))))
    (if found
        (nconc (nreverse prefix) cur)
      outer-stack)))

(defun ratex--outer-clear-quotes (outer-stack)
  "Return OUTER-STACK with paragraph-bounded prose quote entries removed."
  (cl-remove-if (lambda (entry)
                  (memq (car entry) '(?\" ?\' tex-dquote)))
                outer-stack))

(defun ratex--remove-first-assoc (key alist)
  "Return ALIST without the first entry whose key equals KEY."
  (let ((prefix nil)
        (cur alist)
        (found nil))
    (while (and cur (not found))
      (if (equal (caar cur) key)
          (setq found t cur (cdr cur))
        (push (car cur) prefix)
        (setq cur (cdr cur))))
    (if found
        (nconc (nreverse prefix) cur)
      alist)))

(defun ratex--build-fragment (beg end fixed-delim-len)
  "Extract fragment details between BEG and END using FIXED-DELIM-LEN."
  (let ((c-beg (+ beg (or fixed-delim-len 0)))
        (c-end (- end (or fixed-delim-len 0))))
    `((begin . ,beg)
      (end . ,end)
      (content . ,(buffer-substring-no-properties c-beg c-end))
      (open . ,(if fixed-delim-len (buffer-substring-no-properties beg c-beg) ""))
      (close . ,(if fixed-delim-len (buffer-substring-no-properties c-end end) "")))))

(defun ratex--dquote-non-opener-p (pos pmin pmax)
  "Return non-nil if double quote at POS between PMIN and PMAX cannot open."
  (let ((prev (and (> pos pmin) (char-before pos)))
        (next (and (< (1+ pos) pmax) (char-after (1+ pos)))))
    (or (null next)
        (ratex--ws-p next)
        (ratex--ascii-alnum-p prev)
        (and (memq prev '(?\) ?\] ?\}))
             (or (null next) (ratex--ws-p next))))))

(defun ratex--dquote-inch-or-umlaut-p (pos pmin pmax)
  "Return non-nil if double quote at POS in PMIN..PMAX is an inch mark or umlaut."
  (let ((prev (and (> pos pmin) (char-before pos)))
        (next (and (< (1+ pos) pmax) (char-after (1+ pos)))))
    (or
     (and (ratex--ascii-digit-p prev)
          (or (null next) (ratex--ws-p next)
              (memq next '(?. ?, ?\; ?: ?! ?? ?\) ?\] ?\}))))
     (and (memq prev '(?\) ?\] ?\}))
          (or (null next) (ratex--ws-p next)))
     (and (ratex--ascii-alnum-p prev)
          (not (ratex--ascii-digit-p prev))
          (ratex--ascii-alnum-p next)))))

(defun ratex--plural-possessive-p (pos pmin pmax)
  "Return non-nil if apostrophe at POS in PMIN..PMAX is a plural possessive."
  (let ((prev (and (> pos pmin) (char-before pos)))
        (prev2 (and (> (1- pos) pmin) (char-before (1- pos))))
        (next (and (< (1+ pos) pmax) (char-after (1+ pos)))))
    (and (memq prev '(?s ?S))
         (ratex--ascii-alnum-p prev2)
         (or (null next) (ratex--ws-p next)
             (memq next '(?. ?, ?\; ?: ?! ?? ?\) ?\] ?\}))))))

(defun ratex--ignored-apostrophe-p (pos pmin pmax)
  "Return non-nil if single quote at POS in PMIN..PMAX is an apostrophe."
  (let ((prev (and (> pos pmin) (char-before pos)))
        (next (and (< (1+ pos) pmax) (char-after (1+ pos)))))
    (or
     (and (ratex--alnum-before-p pos)
          (ratex--alnum-at-p (1+ pos)))
     (and (ratex--alnum-before-p pos)
          (or (null next) (ratex--ws-p next)
              (memq next '(?. ?, ?\; ?: ?! ?? ?\) ?\] ?\}))))
     (and (memq prev '(?$ ?\) ?\] ?\}))
          (eq next ?s)
          (not (ratex--alnum-at-p (+ pos 2)))))))

(defun ratex--commented-by-percent-on-line-p (pos &optional min-pos)
  "Return non-nil if an unescaped `%' precedes POS on the same line.
When MIN-POS is non-nil, ignore characters before MIN-POS."
  (save-excursion
    (goto-char pos)
    (let ((lbeg (max (line-beginning-position) (or min-pos (point-min))))
          found)
      (goto-char lbeg)
      (while (and (< (point) pos) (not found))
        (skip-chars-forward "^%\\\\" pos)
        (when (< (point) pos)
          (if (eq (char-after) ?\\)
              (forward-char (min 2 (- pos (point))))
            (setq found t))))
      found)))

;;;; Layer 1: Mode-Aware Block, Line, and Command Exclusion Pass

(defun ratex--collect-prog-exclusions (pmin pmax)
  "Collect string and comment exclusion spans between PMIN and PMAX."
  (when syntax-propertize-function
    (syntax-propertize pmax))
  (let ((spans nil))
    (save-excursion
      (goto-char pmin)
      (while (< (point) pmax)
        (let ((ppss (parse-partial-sexp (point) pmax nil nil nil 'syntax-table)))
          (when (or (nth 3 ppss) (nth 4 ppss))
            (let ((beg (nth 8 ppss))
                  (end-ppss (parse-partial-sexp (point) pmax nil nil ppss 'syntax-table)))
              (while (and (< (point) pmax) (or (nth 3 end-ppss) (nth 4 end-ppss)))
                (setq end-ppss (parse-partial-sexp (point) pmax nil nil end-ppss 'syntax-table)))
              (push (list beg (point) 'opaque) spans))))))
    (vconcat (nreverse spans))))

(defun ratex--find-closing-fence (fence-char open-len pmax fail-cache)
  "Find a closing fence for FENCE-CHAR of length at least OPEN-LEN before PMAX.
Uses FAIL-CACHE to avoid quadratic rescans on unclosed fences."
  (let ((key (cons fence-char open-len)))
    (unless (and fail-cache
                 (let ((fp (gethash key fail-cache)))
                   (and fp (>= (point) fp))))
      (let ((re (format "^[ \t]*\\(?:>[ \t]*\\)*%c\\{%d,\\}[ \t]*$" fence-char open-len))
            (start (point)))
        (save-excursion
          (if (re-search-forward re pmax t)
              (match-end 0)
            (when fail-cache
              (puthash key start fail-cache))
            nil))))))

(defun ratex--tex-quote-closes-before-backticks-p (n pmax)
  "Return non-nil if N-backtick TeX quote closes before N backticks before PMAX."
  (save-excursion
    (let ((para-end (save-excursion
                      (if (re-search-forward "\n[ \t]*\n" pmax t)
                          (match-beginning 0)
                        pmax)))
          (found-tex nil)
          (found-bt nil))
      (cond
       ((= n 2)
        (while (and (< (point) para-end) (not found-tex) (not found-bt))
          (skip-chars-forward "^`'" para-end)
          (when (< (point) para-end)
            (let ((ch (char-after)))
              (cond
               ((and (eq ch ?\') (eq (char-after (1+ (point))) ?\'))
                (setq found-tex t))
               ((eq ch ?\`)
                (let ((len (skip-chars-forward "`" para-end)))
                  (when (= len 2) (setq found-bt t))))
               (t (forward-char 1))))))
        found-tex)
       ((= n 1)
        (let ((saw-non-ws nil))
          (while (and (< (point) para-end) (not found-tex) (not found-bt))
            (let ((start-p (point)))
              (skip-chars-forward "^\\\\`'" para-end)
              (when (> (point) start-p) (setq saw-non-ws t)))
            (when (< (point) para-end)
              (let ((ch (char-after)))
                (cond
                 ((eq ch ?\\)
                  (setq saw-non-ws t)
                  (forward-char (min 2 (- para-end (point)))))
                 ((eq ch ?\`)
                  (let ((len (skip-chars-forward "`" para-end)))
                    (if (= len 1) (setq found-bt t) (setq saw-non-ws t))))
                 ((eq ch ?\')
                  (let ((mid-word (and (ratex--alnum-before-p (point))
                                       (ratex--alnum-at-p (1+ (point)))))
                        (after-ws (or (= (point) (point-min))
                                      (ratex--ws-p (char-before (point))))))
                    (if (and saw-non-ws (not mid-word) (not after-ws))
                        (setq found-tex t)
                      (forward-char 1))))
                 (t (forward-char 1)))))))
        found-tex)
       (t nil)))))

(defun ratex--find-inline-run-close (ch n pmax fail-cache &optional single-line)
  "Find an exact run of N copies of CH before PMAX, caching misses in FAIL-CACHE.
When SINGLE-LINE is non-nil, stop at the end of the current line."
  (save-excursion
    (let* ((bound (if single-line
                      (min pmax (line-end-position))
                    (save-excursion
                      (if (re-search-forward "\n[ \t]*\n" pmax t)
                          (match-beginning 0)
                        pmax))))
           (key (list 'inline-run ch n bound))
           (ch-str (char-to-string ch))
           (skip-str (concat "^" ch-str)))
      (unless (and fail-cache (gethash key fail-cache))
        (let (found)
          (while (and (< (point) bound) (not found))
            (skip-chars-forward skip-str bound)
            (when (< (point) bound)
              (let ((len (skip-chars-forward ch-str bound)))
                (when (= len n)
                  (setq found (point))))))
          (unless found
            (when fail-cache (puthash key t fail-cache)))
          found)))))

(defun ratex--in-range-vec-p (vec pos)
  "Return non-nil if POS lies inside any `(BEG . END)' pair in sorted VEC."
  (let ((lo 0)
        (hi (1- (length vec)))
        found)
    (while (and (<= lo hi) (not found))
      (let* ((mid (/ (+ lo hi) 2))
             (entry (aref vec mid)))
        (cond
         ((< pos (car entry)) (setq hi (1- mid)))
         ((>= pos (cdr entry)) (setq lo (1+ mid)))
         (t (setq found t)))))
    found))

(defun ratex--collect-exclusions (mode-kind pmin pmax)
  "Collect Layer 1 exclusions for MODE-KIND between PMIN and PMAX.
Return `(SPANS . LATEX-SUBREGIONS)' where SPANS is a sorted vector of
`(BEG END KIND)' entries and LATEX-SUBREGIONS tracks Org embedded LaTeX."
  (if (eq mode-kind 'prog)
      (cons (ratex--collect-prog-exclusions pmin pmax) [])
    (let ((spans nil)
          (latex-subregions nil)
          (fail-cache (make-hash-table :test #'equal))
          (no-html-comment-close nil)
          (in-org-latex-end nil)
          (case-fold-search nil)
          (skip-re (if (memq mode-kind '(org latex))
                       "^\\\\<`%\n"
                     "^\\\\<`\n")))
      (save-excursion
        (goto-char pmin)
        (while (< (point) pmax)
          (when (and in-org-latex-end (>= (point) in-org-latex-end))
            (setq in-org-latex-end nil))
          (let ((bol-handled nil))
            (when (or (= (point) pmin) (eq (char-before (point)) ?\n))
              (cond
               ;; Org blocks and BOL `# ' comments (outside embedded LaTeX bodies)
               ((and (eq mode-kind 'org) (not in-org-latex-end)
                     (let ((case-fold-search t))
                       (looking-at "[ \t]*#\\+begin_\\([a-zA-Z0-9_-]+\\)\\(?:[ \t]+\\([^\n]*\\)\\)?[ \t]*$")))
                (let* ((blk-beg (point))
                       (blk-type (downcase (match-string-no-properties 1)))
                       (blk-args (or (match-string-no-properties 2) ""))
                       (hdr-end (match-end 0))
                       (lang (if (member blk-type '("src" "export"))
                                 (downcase (or (car (split-string (string-trim blk-args))) ""))
                               ""))
                       (is-latex-src (and (member blk-type '("src" "export"))
                                          (member lang '("latex" "tex"))))
                       (is-opaque
                        (cond
                         ((member blk-type '("verbatim" "example" "comment")) t)
                         ((member blk-type '("src" "export")) (not is-latex-src))
                         (t nil))))
                  (cond
                   (is-opaque
                    (let* ((case-fold-search t)
                           (end-key (cons 'org-end blk-type))
                           (end-re (format "^[ \t]*#\\+end_%s[ \t]*$" (regexp-quote blk-type))))
                      (goto-char hdr-end)
                      (if (and (not (gethash end-key fail-cache))
                               (re-search-forward end-re pmax t))
                          (progn
                            (push (list blk-beg (match-end 0) 'opaque) spans)
                            (goto-char (match-end 0))
                            (setq bol-handled t))
                        (puthash end-key t fail-cache)
                        (goto-char hdr-end)
                        (setq bol-handled t))))
                   (is-latex-src
                    (let* ((case-fold-search t)
                           (end-re (format "^[ \t]*#\\+end_%s[ \t]*$" (regexp-quote blk-type)))
                           (body-end (save-excursion
                                       (goto-char hdr-end)
                                       (when (re-search-forward end-re pmax t)
                                         (match-beginning 0)))))
                      (when body-end
                        (push (cons hdr-end body-end) latex-subregions)
                        (setq in-org-latex-end body-end))
                      (goto-char hdr-end)
                      (setq bol-handled t)))
                   (t
                    (goto-char hdr-end)
                    (setq bol-handled t)))))
               ((and (eq mode-kind 'org)
                     (let ((case-fold-search t))
                       (looking-at "[ \t]*#\\+end_[a-zA-Z0-9_-]+[ \t]*$")))
                (goto-char (match-end 0))
                (setq bol-handled t))
               ((and (eq mode-kind 'org) (not in-org-latex-end)
                     (looking-at "[ \t]*#\\(?:[ \t].*\\|$\\)"))
                (push (list (point) (match-end 0) 'opaque) spans)
                (goto-char (match-end 0))
                (setq bol-handled t))
               ;; Multiline fenced code blocks (``` or ~~~)
               ((and (not in-org-latex-end)
                     (looking-at "[ \t]*\\(?:>[ \t]*\\)*\\(`\\{3,\\}\\|~\\{3,\\}\\)"))
                (let* ((fence-beg (point))
                       (fence-str (match-string-no-properties 1))
                       (fence-char (aref fence-str 0))
                       (fence-len (length fence-str))
                       (after-fence (match-end 1))
                       (eol (min pmax (line-end-position)))
                       (info (buffer-substring-no-properties after-fence eol)))
                  (when (and (< eol pmax)
                             (not (and (eq fence-char ?\`) (string-match-p "`" info)))
                             (not (and (eq fence-char ?~) (string-match-p "~" info))))
                    (goto-char (1+ eol))
                    (if-let* ((close-end (ratex--find-closing-fence
                                          fence-char fence-len pmax fail-cache)))
                        (progn
                          (push (list fence-beg close-end 'opaque) spans)
                          (goto-char close-end)
                          (setq bol-handled t))
                      (goto-char after-fence)
                      (setq bol-handled t)))
                  (unless bol-handled
                    (goto-char fence-beg))))))
            (unless bol-handled
              (skip-chars-forward skip-re pmax)
              (when (< (point) pmax)
                (let ((ch (char-after)))
                  (cond
                   ((eq ch ?\n)
                    (forward-char 1))
                   ;; Skip inline backtick runs in Layer 1 without emitting spans so
                   ;; `<!--` or `\begin{verbatim}` inside inline code cannot swallow prose.
                   ((eq ch ?\`)
                    (let* ((run-len (skip-chars-forward "`" pmax))
                           (is-tex-quote
                            (or (and (= run-len 2)
                                     (ratex--tex-quote-closes-before-backticks-p 2 pmax))
                                (and (= run-len 1)
                                     (or (eq mode-kind 'latex) in-org-latex-end)
                                     (ratex--tex-quote-closes-before-backticks-p 1 pmax)))))
                      (unless is-tex-quote
                        (when-let* ((close-end (ratex--find-inline-run-close
                                                ?\` run-len pmax fail-cache)))
                          (goto-char close-end)))))
                   ((eq ch ?\\)
                    (cond
                     ;; \verb<non-letter>...<delim> or \verb*<delim>...<delim>
                     ((looking-at "\\\\verb\\(?:\\*\\([^\n]\\)\\|\\([^a-zA-Z*\n]\\)\\)")
                      (let* ((vbeg (point))
                             (delim (aref (or (match-string-no-properties 1)
                                              (match-string-no-properties 2))
                                          0))
                             (eol (min pmax (line-end-position))))
                        (goto-char (match-end 0))
                        (if (search-forward (char-to-string delim) eol t)
                            (push (list vbeg (point) 'opaque) spans)
                          (goto-char (+ vbeg 2)))))
                     ;; \lstinline[...]<delim>...<delim> or \lstinline<non-letter>...<delim>
                     ((looking-at "\\\\lstinline\\(?:\\[[^]\n]*\\]\\([^\n]\\)\\|\\([^a-zA-Z\n]\\)\\)")
                      (let* ((lbeg (point))
                             (delim (aref (or (match-string-no-properties 1)
                                              (match-string-no-properties 2))
                                          0))
                             (close-ch (if (eq delim ?\{) ?\} delim))
                             (eol (min pmax (line-end-position))))
                        (goto-char (match-end 0))
                        (if (search-forward (char-to-string close-ch) eol t)
                            (push (list lbeg (point) 'opaque) spans)
                          (goto-char (+ lbeg 2)))))
                     ;; Opaque LaTeX environments: \begin{verbatim}...\end{verbatim}, etc.
                     ((looking-at "\\\\begin{\\([a-zA-Z0-9*]+\\)}")
                      (let* ((ebeg (point))
                             (env (match-string-no-properties 1))
                             (hdr-end (match-end 0)))
                        (if (member env ratex-opaque-environments)
                            (let ((end-key (cons 'tex-end env))
                                  (end-re (concat "\\\\end{" (regexp-quote env) "}")))
                              (goto-char hdr-end)
                              (if (and (not (gethash end-key fail-cache))
                                       (re-search-forward end-re pmax t))
                                  (push (list ebeg (match-end 0) 'opaque) spans)
                                (puthash end-key t fail-cache)
                                (goto-char hdr-end)))
                          (goto-char hdr-end))))
                     (t
                      (forward-char (min 2 (- pmax (point)))))))
                   ;; LaTeX % comments (in latex-mode and inside Org #+begin_src latex)
                   ((and (or (eq mode-kind 'latex) in-org-latex-end) (eq ch ?%))
                    (let ((cbeg (point))
                          (eol (min pmax (line-end-position))))
                      (push (list cbeg eol 'math-comment) spans)
                      (goto-char eol)))
                   ;; HTML comments <!-- ... --> (not in LaTeX mode or Org latex src blocks)
                   ((and (not (eq mode-kind 'latex))
                         (not in-org-latex-end)
                         (eq ch ?<)
                         (looking-at "<!--"))
                    (let ((cbeg (point)))
                      (if no-html-comment-close
                          (goto-char (+ cbeg 4))
                        (goto-char (match-end 0))
                        (if (search-forward "-->" pmax t)
                            (push (list cbeg (point) 'opaque) spans)
                          (setq no-html-comment-close t)
                          (goto-char (+ cbeg 4))))))
                   (t
                    (forward-char 1)))))))))
      (cons (vconcat (nreverse spans))
            (vconcat (nreverse latex-subregions))))))

(defun ratex--find-exclusion-at (spans pos)
  "Binary search SPANS vector for an exclusion covering POS."
  (let ((lo 0)
        (hi (1- (length spans)))
        res)
    (while (and (<= lo hi) (not res))
      (let* ((mid (/ (+ lo hi) 2))
             (entry (aref spans mid))
             (beg (nth 0 entry))
             (end (nth 1 entry)))
        (cond
         ((< pos beg) (setq hi (1- mid)))
         ((>= pos end) (setq lo (1+ mid)))
         (t (setq res entry)))))
    res))

(defun ratex--first-exclusion-index (spans pos)
  "Return the earliest index in SPANS whose end exceeds POS."
  (let ((lo 0)
        (hi (length spans)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (> (nth 1 (aref spans mid)) pos)
            (setq hi mid)
          (setq lo (1+ mid)))))
    lo))

;;;; Lazy O(N) Structural Match Tables

(defun ratex--get-env-match-table (env env-tables pmin pmax spans)
  "Build or reuse O(N) match table for ENV in ENV-TABLES over PMIN..PMAX.
Exclusions in SPANS and `%' comments inside active environments are ignored."
  (or (gethash env env-tables)
      (save-match-data
        (let* ((tbl (make-hash-table :test #'eql))
               (qenv (regexp-quote env))
               (re (concat "\\\\\\(begin\\|end\\){" qenv "}"))
               (stack nil)
               (ex-idx 0)
               (n-ex (length spans)))
          (save-excursion
            (goto-char pmin)
            (while (re-search-forward re pmax t)
              (let ((mbeg (match-beginning 0))
                    (mend (match-end 0))
                    (kind (match-string-no-properties 1)))
                (let ((bs 0) (p mbeg))
                  (while (and (> p pmin) (eq (char-before p) ?\\))
                    (setq bs (1+ bs) p (1- p)))
                  (when (= (% bs 2) 0)
                    (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) mbeg))
                      (setq ex-idx (1+ ex-idx)))
                    (let ((ex (and (< ex-idx n-ex) (aref spans ex-idx))))
                      (cond
                       ((and ex (>= mbeg (nth 0 ex)) (< mbeg (nth 1 ex)))
                        nil)
                       ((and stack (ratex--commented-by-percent-on-line-p mbeg (car stack)))
                        (goto-char (min pmax (line-end-position))))
                       ((string= kind "begin")
                        (push mbeg stack))
                       (stack
                        (puthash (pop stack) mend tbl)))))))))
          (puthash env tbl env-tables)
          tbl))))

(defun ratex--skip-prose-quote-for-map (ch pmax spans)
  "Skip a balanced prose quote delimited by CH before PMAX, respecting SPANS."
  (let ((start (point))
        (skip-str (format "^%c\\\\\n" ch)))
    (forward-char 1)
    (let ((ex-idx (ratex--first-exclusion-index spans (point)))
          (n-ex (length spans))
          closed aborted)
      (while (and (< (point) pmax) (not closed) (not aborted))
        (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
          (setq ex-idx (1+ ex-idx)))
        (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
               (lim (if ex (min pmax (nth 0 ex)) pmax)))
          (if (and ex (>= (point) (nth 0 ex)))
              (goto-char (min pmax (nth 1 ex)))
            (skip-chars-forward skip-str lim)
            (when (< (point) lim)
              (let ((c (char-after)))
                (cond
                 ((eq c ?\n)
                  (if (looking-at "\n[ \t]*\n") (setq aborted t) (forward-char 1)))
                 ((eq c ?\\) (forward-char (min 2 (- lim (point)))))
                 ((eq c ch)
                  (if (and (eq ch ?\') (ratex--alnum-before-p (point)) (ratex--alnum-at-p (1+ (point))))
                      (forward-char 1)
                    (forward-char 1)
                    (setq closed t)))
                 (t (forward-char 1))))))))
      (if closed t (goto-char start) nil))))

(defun ratex--get-pair-match-table (close-char pair-tables pmin pmax spans fail-cache)
  "Build or reuse O(N) pair table for CLOSE-CHAR in PAIR-TABLES over PMIN..PMAX.
Skips exclusions in SPANS, inline backticks (via FAIL-CACHE), escapes,
and balanced prose quotes."
  (or (gethash close-char pair-tables)
      (let* ((open-char (car (rassq close-char ratex--paired-delimiters)))
             (tbl (make-hash-table :test #'eql))
             (skip-str (ratex--negated-skip-chars
                        (delq nil (list open-char close-char ?\\ ?\" ?\' ?\`))))
             (stack nil)
             (ex-idx 0)
             (n-ex (length spans)))
        (when open-char
          (save-excursion
            (goto-char pmin)
            (while (< (point) pmax)
              (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
                (setq ex-idx (1+ ex-idx)))
              (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
                     (lim (if ex (min pmax (nth 0 ex)) pmax)))
                (if (and ex (>= (point) (nth 0 ex)))
                    (goto-char (min pmax (nth 1 ex)))
                  (skip-chars-forward skip-str lim)
                  (when (< (point) lim)
                    (let ((c (char-after)))
                      (cond
                       ((eq c ?\\) (forward-char (min 2 (- lim (point)))))
                       ((eq c ?\`)
                        (let ((run-len (skip-chars-forward "`" lim)))
                          (when-let* ((bt-end (ratex--find-inline-run-close
                                               ?\` run-len pmax fail-cache)))
                            (goto-char bt-end))))
                       ((and (eq c ?\") (not (ratex--dquote-non-opener-p (point) pmin pmax)))
                        (unless (ratex--skip-prose-quote-for-map ?\" lim spans)
                          (forward-char 1)))
                       ((and (eq c ?\') (not (ratex--ignored-apostrophe-p (point) pmin pmax)))
                        (unless (ratex--skip-prose-quote-for-map ?\' lim spans)
                          (forward-char 1)))
                       ((eq c open-char)
                        (push (point) stack)
                        (forward-char 1))
                       ((eq c close-char)
                        (when stack
                          (puthash (pop stack) (point) tbl))
                        (forward-char 1))
                       (t (forward-char 1))))))))))
        (puthash close-char tbl pair-tables)
        tbl)))

(defun ratex--has-blank-line-p (beg end)
  "Return non-nil if a blank line exists between BEG and END."
  (save-excursion
    (goto-char beg)
    (and (re-search-forward "\n[ \t]*\n" end t) t)))

(defun ratex--cross-check-aborts-p (outer-close beg end pmin pmax spans fail-cache)
  "Return non-nil if a cross-matched closer at END should abort the fragment.
Scans BEG..END (within PMIN..PMAX, respecting SPANS and FAIL-CACHE).
Returns nil if an unmatched OUTER-CLOSE appears in prose before END or if
END lies inside a subsequent math fragment (e.g. `($[0, 1)$ and $(0, 1]$)')."
  (if (>= beg end)
      t
    (let* ((open-char (car (rassq outer-close ratex--paired-delimiters)))
           (skip-str (ratex--negated-skip-chars
                      (delq nil (list open-char outer-close ?$ ?\\ ?\" ?\' ?\`))))
           (ex-idx (ratex--first-exclusion-index spans beg))
           (n-ex (length spans))
           (depth 0)
           (in-dollar nil)
           (in-ddollar nil)
           (in-paren-math nil)
           (in-brack-math nil)
           (outer-closed nil))
      (save-excursion
        (goto-char beg)
        (while (and (< (point) end) (not outer-closed))
          (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
            (setq ex-idx (1+ ex-idx)))
          (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
                 (lim (if ex (min end (nth 0 ex)) end)))
            (if (and ex (>= (point) (nth 0 ex)))
                (goto-char (min end (nth 1 ex)))
              (skip-chars-forward skip-str lim)
              (when (< (point) lim)
                (let ((c (char-after))
                      (in-math (or in-dollar in-ddollar in-paren-math in-brack-math)))
                  (cond
                   ((eq c ?\\)
                    (cond
                     ((looking-at-p "\\\\(")
                      (setq in-paren-math t)
                      (forward-char (min 2 (- lim (point)))))
                     ((looking-at-p "\\\\)")
                      (setq in-paren-math nil)
                      (forward-char (min 2 (- lim (point)))))
                     ((looking-at-p "\\\\\\[")
                      (setq in-brack-math t)
                      (forward-char (min 2 (- lim (point)))))
                     ((looking-at-p "\\\\]")
                      (setq in-brack-math nil)
                      (forward-char (min 2 (- lim (point)))))
                     (t
                      (forward-char (min 2 (- lim (point)))))))
                   ((eq c ?$)
                    (let ((run-len (skip-chars-forward "$" lim)))
                      (cond
                       ((= run-len 2) (setq in-ddollar (not in-ddollar)))
                       ((= run-len 1) (setq in-dollar (not in-dollar))))))
                   ((and (not in-math) (eq c ?\`))
                    (let ((run-len (skip-chars-forward "`" lim)))
                      (when-let* ((bt-end (ratex--find-inline-run-close
                                           ?\` run-len pmax fail-cache)))
                        (goto-char (min end bt-end)))))
                   ((and (not in-math) (eq c ?\")
                         (not (ratex--dquote-non-opener-p (point) pmin pmax)))
                    (unless (ratex--skip-prose-quote-for-map ?\" lim spans)
                      (forward-char 1)))
                   ((and (not in-math) (eq c ?\')
                         (not (ratex--ignored-apostrophe-p (point) pmin pmax)))
                    (unless (ratex--skip-prose-quote-for-map ?\' lim spans)
                      (forward-char 1)))
                   ((and (not in-math) open-char (eq c open-char))
                    (setq depth (1+ depth))
                    (forward-char 1))
                   ((and (not in-math) (eq c outer-close))
                    (if (> depth 0)
                        (progn (setq depth (1- depth)) (forward-char 1))
                      (setq outer-closed t)))
                   (t (forward-char 1)))))))))
      (and (not outer-closed)
           (not (or in-dollar in-ddollar in-paren-math in-brack-math))))))

(defun ratex--opener-closes-ahead-p (open-pos close-char m-end para-bound
                                              pair-tables pmin pmax spans fail-cache)
  "Return non-nil if opener at OPEN-POS closes via CLOSE-CHAR at or after M-END.
Respects PARA-BOUND and consults PAIR-TABLES over PMIN..PMAX, SPANS,
and FAIL-CACHE in O(1) after lazy table construction."
  (let* ((tbl (ratex--get-pair-match-table close-char pair-tables pmin pmax spans fail-cache))
         (cpos (gethash open-pos tbl)))
    (and cpos
         (>= cpos m-end)
         (or (not para-bound)
             (not (ratex--has-blank-line-p m-end cpos)))
         cpos)))

;;;; Layer 2: Outer-Loop Verbatim Helpers

(defun ratex--scan-org-verbatim (ch pmax fail-cache)
  "Scan Org inline verbatim or code delimited by CH at point before PMAX.
Memoizes per-line misses in FAIL-CACHE to keep scanning linear."
  (let ((start (point)))
    (when (and
           (or (= start (point-min))
               (memq (char-before start) '(?\s ?\t ?\n ?- ?\( ?\{ ?\' ?\")))
           (< (1+ start) pmax)
           (let ((next (char-after (1+ start))))
             (and (not (ratex--ws-p next))
                  (not (eq next ch)))))
      (let ((line-key (list 'org-verb ch (line-beginning-position))))
        (unless (and fail-cache (gethash line-key fail-cache))
          (save-excursion
            (goto-char (1+ start))
            (let ((para-end (save-excursion
                              (if (re-search-forward "\n[ \t]*\n" pmax t)
                                  (match-beginning 0)
                                pmax)))
                  (newlines 0)
                  (saw-any-valid-close nil)
                  found)
              (while (and (< (point) para-end) (<= newlines 1) (not found))
                (skip-chars-forward (if (eq ch ?=) "^=\n" "^~\n") para-end)
                (when (< (point) para-end)
                  (let ((c (char-after)))
                    (cond
                     ((eq c ?\n)
                      (setq newlines (1+ newlines))
                      (forward-char 1))
                     ((eq c ch)
                      (let ((prev (char-before (point)))
                            (after (char-after (1+ (point)))))
                        (if (and (not (ratex--ws-p prev))
                                 (or (null after)
                                     (>= (1+ (point)) pmax)
                                     (memq after '(?\s ?\t ?\n ?- ?. ?, ?: ?! ?? ?\; ?\' ?\" ?\) ?\} ?\] ?\[))))
                            (progn
                              (setq saw-any-valid-close t)
                              (setq found (1+ (point))))
                          (forward-char 1))))))))
              (when (and (not found) (not saw-any-valid-close) fail-cache)
                (puthash line-key t fail-cache))
              found)))))))

;;;; Layer 2: Coupled Outer-Scope Tracker and Strict Math-Mode Lexer

(defun ratex--single-dollar-open-valid-p (pos pmin pmax)
  "Return non-nil if single `$' at POS in PMIN..PMAX can open inline math."
  (let ((prev (and (> pos pmin) (char-before pos)))
        (next (and (< (1+ pos) pmax) (char-after (1+ pos)))))
    (and
     next
     (not (ratex--ws-p next))
     (not (ratex--ascii-alnum-p prev))
     (not (and (eq prev ?$)
               (> (1- pos) pmin)
               (eq (char-before (1- pos)) ?\\))))))

(defun ratex--single-dollar-close-valid-p (m-beg m-end pmin pmax open-pos)
  "Return non-nil if single `$' at M-BEG..M-END in PMIN..PMAX closes OPEN-POS."
  (let ((prev (and (> m-beg pmin) (char-before m-beg)))
        (next (and (< m-end pmax) (char-after m-end)))
        (open-next (and (< (1+ open-pos) pmax) (char-after (1+ open-pos)))))
    (and
     prev
     (not (ratex--ws-p prev))
     (not (ratex--ascii-digit-p next))
     ;; POSIX shell brace expansion: ${VAR}, ${VAR:-def}, ${arr[0]}, ${1}
     (not (and (eq next ?\{)
               (save-excursion
                 (goto-char m-end)
                 (looking-at-p "{\\(?:[A-Za-z_][A-Za-z0-9_]*[^}\n$]*\\|[0-9@*#?!$-]\\)}"))))
     ;; Shell command substitution: $(cmd)
     (not (and (eq next ?\()
               (or (eq prev ?/) (eq open-next ?\())))
     ;; Shell path variable: $HOME/$USER
     (not (and (eq prev ?/)
               (ratex--ascii-ident-start-p next))))))

(defun ratex--bourbaki-ahead-p (pos close-re para-bound pmax spans)
  "Return non-nil if `]' at POS starts a Bourbaki interval before CLOSE-RE.
Respects PARA-BOUND, PMAX, and exclusions in SPANS."
  (save-excursion
    (goto-char (1+ pos))
    (let ((depth 0)
          (has-sep nil)
          (ex-idx (ratex--first-exclusion-index spans (point)))
          (n-ex (length spans))
          found
          aborted)
      (while (and (< (point) pmax) (not found) (not aborted))
        (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
          (setq ex-idx (1+ ex-idx)))
        (let ((ex (and (< ex-idx n-ex) (aref spans ex-idx))))
          (cond
           ((and ex (>= (point) (nth 0 ex)))
            (if (eq (nth 2 ex) 'opaque)
                (setq aborted t)
              (goto-char (nth 1 ex))))
           ((looking-at close-re) (setq aborted t))
           ((and para-bound (looking-at "\n[ \t]*\n")) (setq aborted t))
           ((eq (char-after) ?\\) (forward-char (min 2 (- pmax (point)))))
           ((memq (char-after) '(?\( ?\{)) (setq depth (1+ depth)) (forward-char 1))
           ((memq (char-after) '(?\) ?\}))
            (if (> depth 0) (progn (setq depth (1- depth)) (forward-char 1)) (setq aborted t)))
           ((and (= depth 0) (memq (char-after) '(?, ?\;))) (setq has-sep t) (forward-char 1))
           ((and (= depth 0) (memq (char-after) '(?\[ ?\])))
            (if has-sep (setq found t) (setq aborted t)))
           (t (forward-char 1)))))
      found)))

(defun ratex--bourbaki-close-lbracket-p (pos close-re pmax)
  "Return non-nil if `[' at POS closes a right-open interval before CLOSE-RE.
PMAX bounds buffer inspection."
  (let ((next (and (< (1+ pos) pmax) (char-after (1+ pos)))))
    (and next
         (or (save-excursion (goto-char (1+ pos)) (looking-at-p close-re))
             (ratex--ws-p next)
             (memq next '(?\\ ?+ ?- ?= ?, ?\; ?\) ?\} ?^ ?_ ?|))))))

(defun ratex--quote-unbalanced-ahead-p (ch pos para-bound pmin pmax spans)
  "Return non-nil if prose CH after POS in PMIN..PMAX is not self-balanced.
Respects PARA-BOUND and exclusions in SPANS."
  (let ((in-quote nil)
        (unmatched-close nil)
        (skip-str (format "^%c\\\\%s" ch (if para-bound "\n" "")))
        (ex-idx (ratex--first-exclusion-index spans pos))
        (n-ex (length spans))
        (aborted nil))
    (save-excursion
      (goto-char pos)
      (while (and (< (point) pmax) (not aborted) (not unmatched-close))
        (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
          (setq ex-idx (1+ ex-idx)))
        (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
               (lim (if ex (min pmax (nth 0 ex)) pmax)))
          (if (and ex (>= (point) (nth 0 ex)))
              (goto-char (min pmax (nth 1 ex)))
            (skip-chars-forward skip-str lim)
            (when (< (point) lim)
              (let ((c (char-after)))
                (cond
                 ((and para-bound (eq c ?\n))
                  (if (looking-at "\n[ \t]*\n") (setq aborted t) (forward-char 1)))
                 ((eq c ?\\) (forward-char (min 2 (- lim (point)))))
                 ((eq c ?\")
                  (cond
                   ((ratex--dquote-inch-or-umlaut-p (point) pmin pmax)
                    (forward-char 1))
                   (in-quote
                    (setq in-quote nil)
                    (forward-char 1))
                   ((not (ratex--dquote-non-opener-p (point) pmin pmax))
                    (setq in-quote t)
                    (forward-char 1))
                   (t
                    (setq unmatched-close t))))
                 ((eq c ?\')
                  (cond
                   ((and (ratex--alnum-before-p (point))
                         (ratex--alnum-at-p (1+ (point))))
                    (forward-char 1))
                   (in-quote
                    (setq in-quote nil)
                    (forward-char 1))
                   ((or (ratex--plural-possessive-p (point) pmin pmax)
                        (and (memq (and (> (point) pmin) (char-before (point))) '(?$ ?\) ?\] ?\}))
                             (eq (char-after (1+ (point))) ?s)
                             (not (ratex--alnum-at-p (+ (point) 2)))))
                    (forward-char 1))
                   ((and (not (ratex--ignored-apostrophe-p (point) pmin pmax))
                         (< (1+ (point)) pmax)
                         (not (ratex--ws-p (char-after (1+ (point))))))
                    (setq in-quote t)
                    (forward-char 1))
                   (t
                    (setq unmatched-close t))))
                 (t (forward-char 1)))))))))
    (or unmatched-close in-quote)))

(defun ratex--quoted-prime-valid-p (pos is-double close-re para-bound pmin pmax spans)
  "Return non-nil if quote at POS inside quoted math is a valid math prime.
When IS-DOUBLE is non-nil, checks a TeX double-quote context.  Scans to
CLOSE-RE respecting PARA-BOUND, PMIN, PMAX, and exclusions in SPANS."
  (let ((prev (and (> pos pmin) (char-before pos)))
        (step (if is-double 2 1)))
    (when (and prev
               (or (ratex--alnum-before-p pos)
                   (memq prev '(?\) ?\] ?\} ?\'))))
      (save-excursion
        (goto-char (+ pos step))
        (let ((ex-idx (ratex--first-exclusion-index spans (point)))
              (n-ex (length spans))
              (close-beg nil)
              (close-end nil)
              (aborted nil))
          (while (and (< (point) pmax) (not close-end) (not aborted))
            (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
              (setq ex-idx (1+ ex-idx)))
            (let ((ex (and (< ex-idx n-ex) (aref spans ex-idx))))
              (cond
               ((and ex (>= (point) (nth 0 ex)))
                (if (eq (nth 2 ex) 'opaque) (setq aborted t) (goto-char (nth 1 ex))))
               ((looking-at close-re)
                (setq close-beg (match-beginning 0))
                (setq close-end (match-end 0)))
               ((and para-bound (looking-at "\n[ \t]*\n"))
                (setq aborted t))
               ((eq (char-after) ?\\)
                (forward-char (min 2 (- pmax (point)))))
               ((and is-double (eq (char-after) ?\`) (eq (char-after (1+ (point))) ?\`))
                (setq aborted t))
               ((and (not is-double) (eq (char-after) ?\'))
                (let ((p2 (and (> (point) pmin) (char-before (point)))))
                  (if (or (ratex--alnum-before-p (point))
                          (memq p2 '(?\) ?\] ?\} ?\')))
                      (forward-char 1)
                    (setq aborted t))))
               (t (forward-char 1)))))
          ;; Reject adjacent single-quoted strings like '$a''$b' where '' precedes
          ;; CLOSE-RE and CLOSE-END is followed by an identifier/opener instead of
          ;; whitespace, punctuation, or closing quote.
          (when (and close-end
                     (not is-double)
                     (>= (- close-beg pmin) 2)
                     (eq (char-before close-beg) ?\')
                     (eq (char-before (1- close-beg)) ?\'))
            (let ((after (and (< close-end pmax) (char-after close-end))))
              (when (and after
                         (not (ratex--ws-p after))
                         (not (memq after '(?\' ?. ?, ?\; ?: ?! ?? ?\) ?\] ?\}))))
                (setq close-end nil))))
          (when close-end
            (goto-char close-end)
            (let ((para-end (save-excursion
                              (if (re-search-forward "\n[ \t]*\n" pmax t)
                                  (match-beginning 0)
                                pmax)))
                  (found-outer nil))
              (while (and (< (point) para-end) (not found-outer))
                (skip-chars-forward "^'\\\\" para-end)
                (when (< (point) para-end)
                  (let ((c (char-after)))
                    (cond
                     ((eq c ?\\) (forward-char (min 2 (- para-end (point)))))
                     ((eq c ?\')
                      (if is-double
                          (if (eq (char-after (1+ (point))) ?\')
                              (setq found-outer t)
                            (forward-char 1))
                        (if (and (ratex--alnum-before-p (point))
                                 (ratex--alnum-at-p (1+ (point))))
                            (forward-char 1)
                          (setq found-outer t))))
                     (t (forward-char 1))))))
              found-outer)))))))

(defun ratex--outer-barrier-p (ch outer-stack para-id
                                  local-stack table-line-p in-text-box)
  "Return non-nil if CH at point violates an OUTER-STACK barrier.
Uses PARA-ID, LOCAL-STACK, TABLE-LINE-P, and IN-TEXT-BOX to enforce
paired closers, prose quotes, HTML tags, environments, and table cells."
  (cond
   ((and table-line-p (eq ch ?|)) t)
   ((and (eq ch ?>) (ratex--outer-has-p ?> outer-stack)) t)
   ((and (eq ch ?\") (ratex--outer-has-p ?\" outer-stack)) t)
   ((and (eq ch ?\')
         (eq (char-after (1+ (point))) ?\')
         (ratex--outer-has-p 'tex-dquote outer-stack))
    t)
   ((and (eq ch ?\')
         (ratex--outer-has-p ?\' outer-stack)
         (not (and (ratex--alnum-before-p (point))
                   (ratex--alnum-at-p (1+ (point))))))
    t)
   ((and (eq ch ?<)
         (looking-at "</\\([a-zA-Z][a-zA-Z0-9-]*\\)[ \t]*>"))
    (and (ratex--outer-has-p (cons 'html (downcase (match-string-no-properties 1)))
                             outer-stack)
         t))
   ((and (eq ch ?\\)
         (looking-at "\\\\end{\\([a-zA-Z0-9*]+\\)}"))
    (and (ratex--outer-has-p (cons 'env (match-string-no-properties 1))
                             outer-stack)
         t))
   ((and (or (memq ch ratex--paired-closers)
             (assq ch ratex--paired-delimiters))
         (not (assoc ch local-stack))
         (if (and in-text-box (memq ch '(?\) ?\])))
             (ratex--outer-has-same-para-p ch para-id outer-stack)
           (ratex--outer-has-p ch outer-stack)))
    t)
   (t nil)))

(defun ratex--scan-text-box (pmax outer-stack para-id spans mode-kind table-line-p)
  "Scan a balanced `{...}' text box inside math up to PMAX.
Enforces OUTER-STACK barriers (using PARA-ID and TABLE-LINE-P), respects
SPANS and MODE-KIND, and allows nested inline `$...$'."
  (let ((depth 1)
        (local-stack nil)
        (ex-idx (ratex--first-exclusion-index spans (point)))
        (n-ex (length spans))
        (aborted nil))
    (while (and (< (point) pmax) (> depth 0) (not aborted))
      (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
        (setq ex-idx (1+ ex-idx)))
      (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
             (lim (if ex (min pmax (nth 0 ex)) pmax)))
        (if (and ex (>= (point) (nth 0 ex)))
            (if (eq (nth 2 ex) 'opaque)
                (setq aborted t)
              (goto-char (nth 1 ex)))
          (skip-chars-forward ratex--math-skip-chars lim)
          (when (< (point) lim)
            (let ((ch (char-after)))
              (cond
               ((eq ch ?\n)
                (if (looking-at "\n[ \t]*\n")
                    (setq aborted t)
                  (forward-char 1)))
               ((eq ch ?\\)
                (cond
                 ((looking-at "\\\\end{\\([a-zA-Z0-9*]+\\)}")
                  (if (ratex--outer-has-p (cons 'env (match-string-no-properties 1)) outer-stack)
                      (setq aborted t)
                    (goto-char (match-end 0))))
                 (t (forward-char (min 2 (- lim (point)))))))
               ((and (eq ch ?%) (not (eq mode-kind 'latex)))
                (goto-char (min lim (line-end-position))))
               ((eq ch ?\{)
                (setq depth (1+ depth))
                (forward-char 1))
               ((eq ch ?\})
                (setq depth (1- depth))
                (forward-char 1))
               ((eq ch ?$)
                (if (eq (char-after (1+ (point))) ?$)
                    (setq aborted t)
                  (let ((inner-start (point))
                        (inner-local nil)
                        (closed nil))
                    (forward-char 1)
                    (while (and (< (point) pmax) (not closed) (not aborted))
                      (let ((ex2 (ratex--find-exclusion-at spans (point))))
                        (cond
                         ((and ex2 (eq (nth 2 ex2) 'opaque)) (setq aborted t))
                         ((and ex2 (eq (nth 2 ex2) 'math-comment)) (goto-char (nth 1 ex2)))
                         ((looking-at "\n[ \t]*\n") (setq aborted t))
                         ((eq (char-after) ?\\)
                          (if (and (looking-at "\\\\end{\\([a-zA-Z0-9*]+\\)}")
                                   (ratex--outer-has-p (cons 'env (match-string-no-properties 1)) outer-stack))
                              (setq aborted t)
                            (forward-char (min 2 (- pmax (point))))))
                         ((eq (char-after) ?$) (forward-char 1) (setq closed t))
                         ((eq (char-after) ?\}) (setq aborted t))
                         ((ratex--outer-barrier-p (char-after) outer-stack para-id
                                                  inner-local table-line-p nil)
                          (setq aborted t))
                         ((assoc (char-after) inner-local)
                          (setq inner-local (ratex--remove-first-assoc (char-after) inner-local))
                          (forward-char 1))
                         ((when-let* ((pair (assq (char-after) ratex--paired-delimiters)))
                            (push (cons (cdr pair) (point)) inner-local)
                            (forward-char 1)
                            t))
                         (t (forward-char 1)))))
                    (unless closed
                      (goto-char (1+ inner-start))
                      (setq aborted t)))))
               ((ratex--outer-barrier-p ch outer-stack para-id
                                        local-stack table-line-p t)
                (setq aborted t))
               ((assoc ch local-stack)
                (setq local-stack (ratex--remove-first-assoc ch local-stack))
                (forward-char 1))
               ((when-let* ((pair (assq ch ratex--paired-delimiters)))
                  (push (cons (cdr pair) (point)) local-stack)
                  (forward-char 1)
                  t))
               (t (forward-char 1))))))))
    (and (= depth 0) (not aborted))))

(defun ratex--scan-math (beg open-len close-re nested-re para-bound
                             outer-stack para-id single-dollar
                             pmin pmax spans mode-kind
                             table-line-p eof-fail-cache pair-tables
                             &optional scan-limit)
  "Scan a math fragment opened at BEG with delimiter length OPEN-LEN.
Searches for CLOSE-RE (tracking NESTED-RE depth) with PARA-BOUND,
OUTER-STACK, PARA-ID, SINGLE-DOLLAR, buffer bounds PMIN..PMAX, Layer 1
SPANS, MODE-KIND, TABLE-LINE-P, EOF-FAIL-CACHE, PAIR-TABLES, and
optional SCAN-LIMIT."
  (if (and eof-fail-cache (not scan-limit)
           (let ((fail-pos (gethash close-re eof-fail-cache)))
             (and fail-pos (>= (point) fail-pos))))
      (progn (goto-char beg) nil)
    (let ((local-stack nil)
          (cross-checks nil)
          (saw-dquote nil)
          (local-dquote nil)
          (local-squote nil)
          (local-backtick nil)
          (env-depth 1)
          (scan-start (point))
          (bound (or scan-limit pmax))
          (saw-closer nil)
          (ex-idx (ratex--first-exclusion-index spans (point)))
          (n-ex (length spans))
          found
          aborted)
      (while (and (< (point) bound) (not found) (not aborted))
        (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
          (setq ex-idx (1+ ex-idx)))
        (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
               (lim (if ex (min bound (nth 0 ex)) bound)))
          (if (and ex (>= (point) (nth 0 ex)))
              (if (eq (nth 2 ex) 'opaque)
                  (setq aborted t)
                (goto-char (min bound (nth 1 ex))))
            (skip-chars-forward ratex--math-skip-chars lim)
            (when (< (point) lim)
              (let ((ch (char-after)))
                (cond
                 ((looking-at close-re)
                  (setq saw-closer t)
                  (if (> env-depth 1)
                      (progn
                        (setq env-depth (1- env-depth))
                        (goto-char (match-end 0)))
                    (let* ((m-beg (match-beginning 0))
                           (m-end (match-end 0))
                           (content-beg (+ beg (or open-len 0)))
                           (content-end (- m-end (or open-len 0))))
                      (cond
                       ((or (<= content-end content-beg)
                            (string-blank-p (buffer-substring-no-properties content-beg content-end)))
                        (setq aborted t))
                       ((and single-dollar
                             (not (ratex--single-dollar-close-valid-p m-beg m-end pmin pmax beg)))
                        (setq aborted t))
                       ((and local-backtick
                             (save-excursion
                               (goto-char m-end)
                               (ratex--find-inline-run-close ?\` (car local-backtick) pmax eof-fail-cache)))
                        (setq aborted t))
                       ((and (or local-dquote saw-dquote)
                             (ratex--quote-unbalanced-ahead-p ?\" m-end t pmin pmax spans))
                        (setq aborted t))
                       ((and local-squote
                             (ratex--quote-unbalanced-ahead-p ?\' m-end t pmin pmax spans))
                        (setq aborted t))
                       ;; Half-open cross-match check: reject `($[1, 2) foo$]' when the
                       ;; cross-matched partner closes in outer prose before outer-close!
                       ((and cross-checks
                             (seq-some (lambda (cc)
                                         (let* ((partner (nth 0 cc))
                                                (opos (nth 1 cc))
                                                (outer-close (nth 2 cc))
                                                (cpos (ratex--opener-closes-ahead-p
                                                       opos partner m-end single-dollar
                                                       pair-tables pmin pmax spans eof-fail-cache)))
                                           (and cpos
                                                (ratex--cross-check-aborts-p
                                                 outer-close m-end cpos pmin pmax spans eof-fail-cache))))
                                       cross-checks))
                        (setq aborted t))
                       ((and local-stack
                             (seq-some (lambda (entry)
                                         (let ((c (nth 0 entry))
                                               (opos (nth 1 entry)))
                                           (and (characterp c)
                                                (ratex--opener-closes-ahead-p
                                                 opos c m-end single-dollar
                                                 pair-tables pmin pmax spans eof-fail-cache))))
                                       local-stack))
                        (setq aborted t))
                       (t
                        (goto-char m-end)
                        (setq found (ratex--build-fragment beg (point) open-len)))))))
                 ((eq ch ?\n)
                  (if (and para-bound (looking-at "\n[ \t]*\n"))
                      (setq aborted t)
                    (forward-char 1)))
                 ((and table-line-p (eq ch ?|))
                  (setq aborted t))
                 ((and (not single-dollar) (not (eq mode-kind 'latex)) (eq ch ?%))
                  (goto-char (min lim (line-end-position))))
                 ((and nested-re (looking-at nested-re))
                  (setq env-depth (1+ env-depth))
                  (goto-char (match-end 0)))
                 ((eq ch ?\\)
                  (cond
                   ((looking-at ratex--sized-delim-re)
                    (goto-char (match-end 0)))
                   ((looking-at ratex--text-box-re)
                    (goto-char (match-end 0))
                    (unless (ratex--scan-text-box pmax outer-stack para-id spans mode-kind table-line-p)
                      (setq aborted t)))
                   ((and open-len (looking-at "\\\\[][()]"))
                    (setq aborted t))
                   ((looking-at "\\\\end{\\([a-zA-Z0-9*]+\\)}")
                    (let ((env (match-string-no-properties 1)))
                      (if (ratex--outer-has-p (cons 'env env) outer-stack)
                          (setq aborted t)
                        (goto-char (match-end 0)))))
                   (t
                    (forward-char (min 2 (- lim (point)))))))
                 ((and (eq ch ?<)
                       (looking-at "</\\([a-zA-Z][a-zA-Z0-9-]*\\)[ \t]*>"))
                  (let ((tag (downcase (match-string-no-properties 1))))
                    (if (ratex--outer-has-p (cons 'html tag) outer-stack)
                        (setq aborted t)
                      (forward-char 1))))
                 ((and (eq ch ?>) (ratex--outer-has-p ?> outer-stack))
                  (setq aborted t))
                 ((eq ch ?\`)
                  (let* ((bt-pos (point))
                         (run-len (skip-chars-forward "`" lim)))
                    (if (and local-backtick (= run-len (car local-backtick)))
                        (setq local-backtick nil)
                      (unless local-backtick
                        (setq local-backtick (cons run-len bt-pos))))))
                 ((eq ch ?\")
                  (if (ratex--outer-has-p ?\" outer-stack)
                      (setq aborted t)
                    (setq saw-dquote t)
                    (setq local-dquote (not local-dquote))
                    (forward-char 1)))
                 ((eq ch ?\')
                  (cond
                   ((and (eq (char-after (1+ (point))) ?\')
                         (ratex--outer-has-p 'tex-dquote outer-stack))
                    (if (ratex--quoted-prime-valid-p (point) t close-re para-bound pmin pmax spans)
                        (forward-char 2)
                      (setq aborted t)))
                   ((ratex--outer-has-p ?\' outer-stack)
                    (if (ratex--quoted-prime-valid-p (point) nil close-re para-bound pmin pmax spans)
                        (forward-char 1)
                      (setq aborted t)))
                   (t
                    (unless (or (ratex--ignored-apostrophe-p (point) pmin pmax)
                                (and (not local-squote)
                                     (let ((prev (and (> (point) pmin) (char-before (point)))))
                                       (or (ratex--alnum-before-p (point))
                                           (memq prev '(?\) ?\] ?\} ?\' ?\{))))))
                      (setq local-squote (not local-squote)))
                    (forward-char 1))))
                 ((memq ch '(?, ?\;))
                  (when local-stack
                    (setcdr (cdr (car local-stack)) t))
                  (forward-char 1))
                 ((or (and (memq ch ratex--paired-closers)
                           (or (assoc ch local-stack)
                               (ratex--outer-has-p ch outer-stack)
                               (not (assq ch ratex--paired-delimiters))))
                      (and (assq ch ratex--paired-delimiters)
                           (ratex--outer-has-p ch outer-stack)
                           (not (assoc ch local-stack))))
                  (cond
                   ((and local-stack (eq (nth 0 (car local-stack)) ch))
                    (pop local-stack)
                    (forward-char 1))
                   ((assoc ch local-stack)
                    (setq local-stack (ratex--remove-first-assoc ch local-stack))
                    (forward-char 1))
                   ((and local-stack
                         (cddr (car local-stack))
                         (or (and (eq ch ?\)) (eq (nth 0 (car local-stack)) ?\]))
                             (and (eq ch ?\]) (eq (nth 0 (car local-stack)) ?\)))))
                    (let ((popped (pop local-stack)))
                      (when (ratex--outer-has-p ch outer-stack)
                        (push (list (nth 0 popped) (nth 1 popped) ch) cross-checks)))
                    (forward-char 1))
                   ((and local-stack
                         (eq (nth 0 (car local-stack)) 'bourbaki)
                         (cddr (car local-stack))
                         (eq ch ?\]))
                    (pop local-stack)
                    (forward-char 1))
                   ((ratex--outer-has-p ch outer-stack)
                    (setq aborted t))
                   ((and (eq ch ?\])
                         (ratex--bourbaki-ahead-p (point) close-re para-bound pmax spans))
                    (push (cons 'bourbaki (cons (point) nil)) local-stack)
                    (forward-char 1))
                   (t
                    (setq aborted t))))
                 ((when-let* ((pair (assq ch ratex--paired-delimiters)))
                    (cond
                     ((and (eq ch ?\[)
                           local-stack
                           (eq (nth 0 (car local-stack)) 'bourbaki)
                           (cddr (car local-stack)))
                      (pop local-stack)
                      (forward-char 1))
                     ((and (eq ch ?\[)
                           local-stack
                           (eq (nth 0 (car local-stack)) ?\])
                           (cddr (car local-stack))
                           (ratex--bourbaki-close-lbracket-p (point) close-re bound))
                      (pop local-stack)
                      (forward-char 1))
                     (t
                      (push (cons (cdr pair) (cons (point) nil)) local-stack)
                      (forward-char 1)))
                    t))
                 (t
                  (forward-char 1))))))))
      (when (and (not found) (not aborted) (not saw-closer) (not scan-limit) eof-fail-cache)
        (let ((prev (gethash close-re eof-fail-cache)))
          (when (or (null prev) (< scan-start prev))
            (puthash close-re scan-start eof-fail-cache))))
      (or found (progn (goto-char beg) nil)))))

(defun ratex--scan-fragment (outer-stack para-id pmin pmax spans mode-kind
                                         table-line-p eof-fail-cache env-tables pair-tables)
  "Try to scan a math fragment at point using OUTER-STACK and PARA-ID.
Uses PMIN, PMAX, SPANS, MODE-KIND, TABLE-LINE-P, EOF-FAIL-CACHE,
ENV-TABLES, and PAIR-TABLES."
  (let ((ch (char-after)))
    (cond
     ((eq ch ?$)
      (let* ((start (point))
             (run-len (save-excursion (skip-chars-forward "$" pmax))))
        (cond
         ((>= run-len 3) nil)
         ((= run-len 2)
          (forward-char 2)
          (ratex--scan-math start 2 "\\$\\$" nil t outer-stack para-id nil
                            pmin pmax spans mode-kind table-line-p eof-fail-cache pair-tables))
         ((= run-len 1)
          (when (ratex--single-dollar-open-valid-p start pmin pmax)
            (forward-char 1)
            (ratex--scan-math start 1 "\\$" nil t outer-stack para-id t
                              pmin pmax spans mode-kind table-line-p eof-fail-cache pair-tables))))))
     ((and (eq ch ?\\) (looking-at "\\\\\\([(\[]\\)"))
      (let* ((start (point))
             (close (if (string= (match-string-no-properties 1) "(") "\\\\)" "\\\\]")))
        (goto-char (match-end 0))
        (ratex--scan-math start 2 close nil t outer-stack para-id nil
                          pmin pmax spans mode-kind table-line-p eof-fail-cache pair-tables)))
     ((and (eq ch ?\\) (looking-at "\\\\begin{\\([a-zA-Z0-9*]+\\)}"))
      (let ((env (match-string-no-properties 1))
            (hdr-end (match-end 0)))
        (when (member env ratex-math-environments)
          (let* ((start (point))
                 (env-tbl (ratex--get-env-match-table env env-tables pmin pmax spans))
                 (match-end-pos (gethash start env-tbl)))
            (when match-end-pos
              (let ((qenv (regexp-quote env)))
                (goto-char hdr-end)
                (ratex--scan-math start nil
                                  (concat "\\\\end{" qenv "}")
                                  (concat "\\\\begin{" qenv "}")
                                  nil outer-stack para-id nil
                                  pmin pmax spans mode-kind table-line-p
                                  eof-fail-cache pair-tables match-end-pos)))))))
     (t nil))))

(defun ratex--has-closing-quote-in-para-p (ch pos pmax spans fail-cache)
  "Return non-nil if unescaped prose CH exists after POS before PMAX in paragraph.
Respects exclusions in SPANS and memoizes misses in FAIL-CACHE."
  (save-excursion
    (goto-char (1+ pos))
    (let* ((para-end (save-excursion
                       (if (re-search-forward "\n[ \t]*\n" pmax t)
                           (match-beginning 0)
                         pmax)))
           (key (list 'no-quote-para ch para-end)))
      (unless (and fail-cache
                   (let ((fp (gethash key fail-cache)))
                     (and fp (>= pos fp))))
        (let ((skip-str (format "^%c\\\\" ch))
              (ex-idx (ratex--first-exclusion-index spans (point)))
              (n-ex (length spans))
              found)
          (while (and (< (point) para-end) (not found))
            (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
              (setq ex-idx (1+ ex-idx)))
            (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
                   (lim (if ex (min para-end (nth 0 ex)) para-end)))
              (if (and ex (>= (point) (nth 0 ex)))
                  (goto-char (min para-end (nth 1 ex)))
                (skip-chars-forward skip-str lim)
                (when (< (point) lim)
                  (let ((c (char-after)))
                    (cond
                     ((eq c ?\\) (forward-char (min 2 (- lim (point)))))
                     ((eq c ch)
                      (let ((ignore-p
                             (and (eq ch ?\')
                                  (ratex--alnum-before-p (point))
                                  (ratex--alnum-at-p (1+ (point))))))
                        (if ignore-p
                            (forward-char 1)
                          (setq found t))))
                     (t (forward-char 1))))))))
          (unless found
            (when fail-cache (puthash key pos fail-cache)))
          found)))))

(defun ratex--scan-full-buffer ()
  "Scan the accessible buffer and return a sorted vector of fragment alists."
  (let ((mode-kind (ratex--mode-kind)))
    (if (and (eq mode-kind 'prog) (not ratex-detect-in-prog-mode))
        []
      (let* ((pmin (point-min))
             (pmax (point-max))
             (l1 (ratex--collect-exclusions mode-kind pmin pmax))
             (spans (car l1))
             (latex-subregions (cdr l1))
             (n-ex (length spans))
             (ex-idx 0)
             (eof-fail-cache (make-hash-table :test #'equal))
             (env-tables (make-hash-table :test #'equal))
             (pair-tables (make-hash-table :test #'eql))
             (skip-chars (if (eq mode-kind 'org)
                             ratex--outer-skip-chars-org
                           ratex--outer-skip-chars))
             (outer-stack nil)
             (para-id 0)
             (table-line-p nil)
             (fragments nil))
        (save-excursion
          (goto-char pmin)
          (when (and (eq mode-kind 'org)
                     (not (ratex--in-range-vec-p latex-subregions (point))))
            (setq table-line-p (looking-at-p "[ \t]*|")))
          (while (< (point) pmax)
            (while (and (< ex-idx n-ex) (<= (nth 1 (aref spans ex-idx)) (point)))
              (setq ex-idx (1+ ex-idx)))
            (let* ((ex (and (< ex-idx n-ex) (aref spans ex-idx)))
                   (limit (if ex (min pmax (nth 0 ex)) pmax)))
              (if (and ex (>= (point) (nth 0 ex)))
                  (goto-char (nth 1 ex))
                (let ((in-org-latex (and (eq mode-kind 'org)
                                         (ratex--in-range-vec-p latex-subregions (point)))))
                  (if (and (eq mode-kind 'org) (not in-org-latex)
                           (or (= (point) pmin) (eq (char-before (point)) ?\n))
                           (looking-at "[ \t]*:\\(?:[ \t].*\\|$\\)"))
                      (goto-char (min limit (match-end 0)))
                    (skip-chars-forward skip-chars limit)
                    (when (< (point) limit)
                      (let ((ch (char-after))
                            (in-org-latex (and (eq mode-kind 'org)
                                               (ratex--in-range-vec-p latex-subregions (point)))))
                        (cond
                         ((eq ch ?\n)
                          (if (looking-at "\n[ \t]*\n")
                              (progn
                                (setq para-id (1+ para-id))
                                (when outer-stack
                                  (setq outer-stack (ratex--outer-clear-quotes outer-stack))
                                  (when (ratex--outer-has-p ?> outer-stack)
                                    (setq outer-stack (ratex--outer-remove-first ?> outer-stack))))
                                (goto-char (min limit (match-end 0))))
                            (forward-char 1)
                            (when (ratex--outer-has-p ?> outer-stack)
                              (setq outer-stack (ratex--outer-remove-first ?> outer-stack))))
                          (when (eq mode-kind 'org)
                            (setq table-line-p
                                  (and (not (ratex--in-range-vec-p latex-subregions (point)))
                                       (looking-at-p "[ \t]*|")))))
                         ((and table-line-p (eq ch ?|))
                          (forward-char 1))
                         ((eq ch ?\`)
                          (let* ((run-len (skip-chars-forward "`" limit))
                                 (is-tex-quote
                                  (and (or (eq mode-kind 'latex) in-org-latex)
                                       (<= run-len 2)
                                       (ratex--tex-quote-closes-before-backticks-p run-len pmax))))
                            (cond
                             ((and is-tex-quote (= run-len 2))
                              (push (cons 'tex-dquote para-id) outer-stack))
                             (is-tex-quote
                              nil)
                             (t
                              (when-let* ((close-end (ratex--find-inline-run-close
                                                      ?\` run-len pmax eof-fail-cache)))
                                (goto-char close-end))))))
                         ((eq ch ?~)
                          (let ((start (point))
                                (run-len (save-excursion (skip-chars-forward "~" limit))))
                            (cond
                             ((>= run-len 3)
                              (forward-char run-len)
                              (when-let* ((close-end (ratex--find-inline-run-close
                                                      ?~ run-len pmax eof-fail-cache t)))
                                (goto-char close-end)))
                             ((and (eq mode-kind 'org) (not in-org-latex))
                              (if-let* ((vend (ratex--scan-org-verbatim ?~ pmax eof-fail-cache)))
                                  (goto-char vend)
                                (goto-char (1+ start))))
                             (t (forward-char 1)))))
                         ((and (eq mode-kind 'org) (not in-org-latex) (eq ch ?=))
                          (if-let* ((vend (ratex--scan-org-verbatim ?= pmax eof-fail-cache)))
                              (goto-char vend)
                            (forward-char 1)))
                         ((and (eq mode-kind 'org) (not in-org-latex) (eq ch ?s)
                               (or (= (point) pmin) (not (ratex--alnum-before-p (point))))
                               (looking-at "src_\\([a-zA-Z0-9_-]+\\)\\(?:\\[[^]\n]*\\]\\)?{"))
                          (let* ((sbeg (point))
                                 (lang (downcase (match-string-no-properties 1))))
                            (goto-char (match-end 0))
                            (unless (member lang '("latex" "tex"))
                              (let ((depth 1)
                                    (para-end (save-excursion
                                                (if (re-search-forward "\n[ \t]*\n" pmax t)
                                                    (match-beginning 0)
                                                  pmax))))
                                (while (and (< (point) para-end) (> depth 0))
                                  (skip-chars-forward "^{}\\\\" para-end)
                                  (when (< (point) para-end)
                                    (pcase (char-after)
                                      (?\\ (forward-char (min 2 (- para-end (point)))))
                                      (?\{ (setq depth (1+ depth)) (forward-char 1))
                                      (?\} (setq depth (1- depth)) (forward-char 1)))))
                                (unless (= depth 0)
                                  (goto-char (1+ sbeg)))))))
                         ((eq ch ?\")
                          (cond
                           ((ratex--outer-has-p ?\" outer-stack)
                            (setq outer-stack (ratex--outer-remove-first ?\" outer-stack))
                            (forward-char 1))
                           ((and (not (ratex--dquote-non-opener-p (point) pmin pmax))
                                 (ratex--has-closing-quote-in-para-p ?\" (point) pmax spans eof-fail-cache))
                            (push (cons ?\" para-id) outer-stack)
                            (forward-char 1))
                           (t (forward-char 1))))
                         ((eq ch ?\')
                          (cond
                           ((and (eq (char-after (1+ (point))) ?\')
                                 (ratex--outer-has-p 'tex-dquote outer-stack))
                            (setq outer-stack (ratex--outer-remove-first 'tex-dquote outer-stack))
                            (forward-char 2))
                           ((and (ratex--alnum-before-p (point))
                                 (ratex--alnum-at-p (1+ (point))))
                            (forward-char 1))
                           ((ratex--outer-has-p ?\' outer-stack)
                            (setq outer-stack (ratex--outer-remove-first ?\' outer-stack))
                            (forward-char 1))
                           ((and (not (ratex--ignored-apostrophe-p (point) pmin pmax))
                                 (< (1+ (point)) pmax)
                                 (not (ratex--ws-p (char-after (1+ (point)))))
                                 (ratex--has-closing-quote-in-para-p ?\' (point) pmax spans eof-fail-cache))
                            (push (cons ?\' para-id) outer-stack)
                            (forward-char 1))
                           (t (forward-char 1))))
                         ((eq ch ?<)
                          (cond
                           ((looking-at "</\\([a-zA-Z][a-zA-Z0-9-]*\\)[ \t]*>")
                            (let ((tag (downcase (match-string-no-properties 1))))
                              (setq outer-stack (ratex--outer-remove-first (cons 'html tag) outer-stack))
                              (goto-char (match-end 0))))
                           ((looking-at ratex--html-open-tag-re)
                            (let* ((tag (downcase (match-string-no-properties 1)))
                                   (m-end (match-end 0))
                                   (self-closing (eq (char-before (1- m-end)) ?/)))
                              (unless (or self-closing (member tag ratex--void-html-tags))
                                (push (cons (cons 'html tag) para-id) outer-stack))
                              (goto-char m-end)))
                           ((or (and (let ((next (and (< (1+ (point)) pmax) (char-after (1+ (point))))))
                                       (memq next '(?$ ?\\)))
                                     (save-excursion
                                       (search-forward ">" (min pmax (line-end-position)) t)))
                                (looking-at-p ratex--angle-autolink-re))
                            (push (cons ?> para-id) outer-stack)
                            (forward-char 1))
                           (t (forward-char 1))))
                         ((eq ch ?>)
                          (when (ratex--outer-has-p ?> outer-stack)
                            (setq outer-stack (ratex--outer-remove-first ?> outer-stack)))
                          (forward-char 1))
                         ((and (or (memq ch ratex--paired-closers)
                                   (assq ch ratex--paired-delimiters))
                               (ratex--outer-has-p ch outer-stack))
                          (setq outer-stack (ratex--outer-remove-first ch outer-stack))
                          (forward-char 1))
                         ((when-let* ((pair (assq ch ratex--paired-delimiters)))
                            (push (cons (cdr pair) para-id) outer-stack)
                            (forward-char 1)
                            t))
                         ((when-let* ((pair (assq ch ratex--ambiguous-openers)))
                            (push (cons (cdr pair) para-id) outer-stack)
                            (forward-char 1)
                            t))
                         ((memq ch ratex--paired-closers)
                          (forward-char 1))
                         ((if-let* ((frag (ratex--scan-fragment
                                           outer-stack para-id pmin pmax spans
                                           (if in-org-latex 'latex mode-kind)
                                           table-line-p eof-fail-cache env-tables pair-tables)))
                              (progn
                                (push frag fragments)
                                t)))
                         ((and (eq ch ?\\) (looking-at "\\\\begin{\\([a-zA-Z0-9*]+\\)}"))
                          (let ((env (match-string-no-properties 1)))
                            (unless (member env ratex-math-environments)
                              (push (cons (cons 'env env) para-id) outer-stack))
                            (goto-char (match-end 0))))
                         ((and (eq ch ?\\) (looking-at "\\\\end{\\([a-zA-Z0-9*]+\\)}"))
                          (let ((env (match-string-no-properties 1)))
                            (setq outer-stack (ratex--outer-remove-first (cons 'env env) outer-stack))
                            (goto-char (match-end 0))))
                         ((eq ch ?\\)
                          (forward-char (min 2 (- limit (point)))))
                         ((eq ch ?$)
                          (let ((run (skip-chars-forward "$" limit)))
                            (when (= run 0) (forward-char 1))))
                         (t
                          (forward-char 1)))))))))))
        (vconcat (nreverse fragments))))))

;;;; Layer 3: Tick-Cached Full-Buffer Fragment Index and Public API

(defvar-local ratex--fragment-cache-key nil
  "Cache key for `ratex--fragment-cache-vec'.")

(defvar-local ratex--fragment-cache-vec nil
  "Cached sorted vector of math fragment alists for the accessible buffer.")

(defun ratex--ensure-fragment-index ()
  "Return an up-to-date cached vector of math fragments for the current buffer."
  (let ((key (list (buffer-chars-modified-tick)
                   (point-min)
                   (point-max)
                   major-mode
                   ratex-math-environments
                   ratex-opaque-environments
                   ratex-detect-in-prog-mode)))
    (unless (equal key ratex--fragment-cache-key)
      (setq ratex--fragment-cache-vec (ratex--scan-full-buffer))
      (setq ratex--fragment-cache-key key))
    ratex--fragment-cache-vec))

(defun ratex-fragments-in-buffer (&optional beg end)
  "Return all math fragments strictly within BEG and END."
  (let* ((vec (ratex--ensure-fragment-index))
         (pmin (point-min))
         (pmax (point-max))
         (cbeg (max pmin (min pmax (or beg pmin))))
         (cend (max pmin (min pmax (or end pmax)))))
    (if (and (= cbeg pmin) (= cend pmax))
        (append vec nil)
      (let ((lo 0)
            (hi (length vec))
            (res nil))
        (while (< lo hi)
          (let* ((mid (/ (+ lo hi) 2))
                 (f (aref vec mid)))
            (if (< (alist-get 'begin f) cbeg)
                (setq lo (1+ mid))
              (setq hi mid))))
        (while (and (< lo (length vec))
                    (<= (alist-get 'end (aref vec lo)) cend))
          (push (aref vec lo) res)
          (setq lo (1+ lo)))
        (nreverse res)))))

(defun ratex-fragment-at-point ()
  "Return the math fragment around point as an alist."
  (let* ((vec (ratex--ensure-fragment-index))
         (pos (point))
         (lo 0)
         (hi (1- (length vec)))
         found)
    (while (and (<= lo hi) (not found))
      (let* ((mid (/ (+ lo hi) 2))
             (f (aref vec mid))
             (b (alist-get 'begin f))
             (e (alist-get 'end f)))
        (cond
         ((< pos b) (setq hi (1- mid)))
         ((>= pos e) (setq lo (1+ mid)))
         (t (setq found f)))))
    found))

(provide 'ratex-math-detect)

;;; ratex-math-detect.el ends here
