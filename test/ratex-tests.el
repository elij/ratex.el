;;; ratex-tests.el --- Tests for ratex.el -*- lexical-binding: t; -*-

;;; Code:

(require 'buttercup)
(require 'ratex)
(require 'ratex-render)
(require 'ratex-math-detect)

(describe "ratex-math-detect"
          (it "should detect standard inline LaTeX mathematical formulas"
              (with-temp-buffer
                (latex-mode)
                (insert "hello \\(x^2\\) world")
                (syntax-propertize (point-max))
                (goto-char 11)
                (let ((fragment (ratex-fragment-at-point)))
                  (expect (alist-get 'content fragment) :to-equal "x^2"))))

          (it "should track points so that it does not detect fragments immediately after a closing delimiter"
              (with-temp-buffer
                (latex-mode)
                (insert "aa \\(x+1\\) bb")
                (syntax-propertize (point-max))
                (goto-char 11)
                (expect (ratex-fragment-at-point) :to-be nil)))

          (it "should successfully identify LaTeX display bracket formulas"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\[x+1\\] b")
                (syntax-propertize (point-max))
                (goto-char 7)
                (let ((fragment (ratex-fragment-at-point)))
                  (expect (alist-get 'content fragment) :to-equal "x+1"))))

          (it "should ignore escaped delimiters during bulk buffer scanning"
              (with-temp-buffer
                (latex-mode)
                (insert "price \\$5 and \\\\(x\\\\) and \\(y\\)")
                (syntax-propertize (point-max))
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 1)
                  (expect (alist-get 'content (car fragments)) :to-equal "y"))))

          (it "should ignore escaped delimiters when checking the fragment at point"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\$x$ b")
                (syntax-propertize (point-max))
                (goto-char 6)
                (expect (ratex-fragment-at-point) :to-be nil))
              (with-temp-buffer
                (latex-mode)
                (insert "a \\\\(x\\\\) b")
                (syntax-propertize (point-max))
                (goto-char 6)
                (expect (ratex-fragment-at-point) :to-be nil)))

          (it "should detect formulas inside Org mode LaTeX source blocks"
              (with-temp-buffer
                (org-mode)
                (insert "#+begin_src latex\n\\(x\\)\n#+end_src\n")
                (syntax-propertize (point-max))
                (goto-char (point-min))
                (search-forward "\\(x")
                (let ((fragment (ratex-fragment-at-point)))
                  (expect fragment :not :to-be nil)
                  (expect (alist-get 'content fragment) :to-equal "x"))
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 1)
                  (expect (alist-get 'content (car fragments)) :to-equal "x"))))

          (it "should detect LaTeX environment blocks"
              (with-temp-buffer
                (latex-mode)
                (insert "text \\begin{align}\na &= b\n\\end{align} text")
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 1)
                  (expect (alist-get 'content (car fragments))
                          :to-equal "\\begin{align}\na &= b\n\\end{align}"))))

          (it "should correctly handle formulas containing internal parentheses and brackets"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(f(x)\\) b \\[g[y]\\] c")
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 2)
                  (expect (alist-get 'content (nth 0 fragments)) :to-equal "f(x)")
                  (expect (alist-get 'content (nth 1 fragments)) :to-equal "g[y]"))))

          (it "should detect dollar sign math formulas"
              (with-temp-buffer
                (latex-mode)
                (insert "inline $x+1$ and display $$y+2$$")
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 2)
                  (expect (alist-get 'content (nth 0 fragments)) :to-equal "x+1")
                  (expect (alist-get 'content (nth 1 fragments)) :to-equal "y+2"))))

          (it "should ignore dollar signs inside quoted strings when matching delimiters"
              (with-temp-buffer
                (latex-mode)
                (insert "set $HOME and pass \"--dir=$HOME/config\"")
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 0)))
              (with-temp-buffer
                (latex-mode)
                (insert "echo \"$HOME\" and inline $x+1$")
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 1)
                  (expect (alist-get 'content (car fragments)) :to-equal "x+1"))))

          (it "should ignore dollar signs inside parenthesis blocks when matching delimiters"
              (with-temp-buffer
                (latex-mode)
                (insert "($ test) ($test)")
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 0)))
              (with-temp-buffer
                (latex-mode)
                (insert "($ test) ($test) and inline $x+1$")
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 1)
                  (expect (alist-get 'content (car fragments)) :to-equal "x+1"))))
          (it "should ignore math delimiters enveloped across symmetric quoted blocks (double, single, backticks, fences)"
              (dolist (text '("\"$\" \"$\""
                              "\"$foo\" \"$bar\""
                              "\"line1\n$a\" \"$b\""
                              "\"$$\" \"$$\""
                              "\"\\(\" \"\\)\""
                              "'$' '$'"
                              "'$HOME' '$USER'"
                              "'don't $a' '$b'"
                              "'$$' '$$'"
                              "'\\(' '\\)'"
                              "`$` `$`"
                              "`$a` and `$b`"
                              "``$a`` and ``$b``"
                              "```\n$a\n```\n```\n$b\n```"
                              "`$$` `$$`"
                              "`\\(` `\\)`"
                              "set $a and '$b'"
                              "set $a and `$b`"))
                (with-temp-buffer
                  (latex-mode)
                  (insert text)
                  (expect (ratex-fragments-in-buffer) :to-equal nil))))

          (it "should preserve valid math alongside apostrophes, prime notation, and unclosed quotes"
              (with-temp-buffer
                (latex-mode)
                (insert "it's $x+1$ and that's $y+2$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("x+1" "y+2")))
              (with-temp-buffer
                (latex-mode)
                (insert "$f'(x) + g'(x)$ and $h'(t)$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("f'(x) + g'(x)" "h'(t)")))
              (with-temp-buffer
                (latex-mode)
                (insert "'unclosed and $x+1$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("x+1")))
              (with-temp-buffer
                (latex-mode)
                (insert "``` unclosed and $x+1$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("x+1"))))

          (it "should ignore math delimiters enveloped across paired blocks (parens, brackets, braces, curly quotes, guillemets)"
              (dolist (text '("($) ($)"
                              "($)($)"
                              "[$] [$]"
                              "{$} {$}"
                              "\u201c$\u201d \u201c$\u201d"
                              "\u2018$\u2019 \u2018$\u2019"
                              "\u00ab$\u00bb \u00ab$\u00bb"
                              "((($a))) ((($b)))"
                              "([{$a}]) ([{$b}])"
                              "($$) ($$)"
                              "[$$] [$$]"
                              "{$$} {$$}"
                              "(\\() (\\))"
                              "[\\(] [\\)]"
                              "{\\(} {\\)}"
                              "set $a and ($b)"
                              "set $a and [$b]"
                              "set $a and {$b}"
                              "foo \\( bar (\\))"))
                (with-temp-buffer
                  (latex-mode)
                  (insert text)
                  (expect (ratex-fragments-in-buffer) :to-equal nil))))

          (it "should still detect valid math fully contained inside paired blocks and after unmatched delimiters"
              (with-temp-buffer
                (latex-mode)
                (insert "($x + 1$) [$y + 2$] {$z + 3$} \u201c$w + 4$\u201d ([{$v$}]) (\\(u\\))")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("x + 1" "y + 2" "z + 3" "w + 4" "v" "u")))
              (with-temp-buffer
                (latex-mode)
                (insert "set $a and ($b) and $c$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("c"))))

          (it "should handle half-open intervals, inequalities, left/right delimiters, and comma-separated values"
              (with-temp-buffer
                (latex-mode)
                (insert "$[0, 1)$ and $(0, 1]$ and ($[0, 1)$) and $\\left( a, b \\right.$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("[0, 1)" "(0, 1]" "[0, 1)" "\\left( a, b \\right.")))
              (with-temp-buffer
                (latex-mode)
                (insert "$a < b$ and $c > d$ and $\\frac{1}{2}$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("a < b" "c > d" "\\frac{1}{2}")))
              (with-temp-buffer
                (latex-mode)
                (insert "costs $5, $10, and $20; echo $a, $b; ($a, $b)")
                (expect (ratex-fragments-in-buffer) :to-equal nil))
              (with-temp-buffer
                (latex-mode)
                (insert "let $x$, $y$, and $a = 1, b = 2$ and ($p$, $q$) and $\\sin^2(x)$$\\csc(x)$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("x" "y" "a = 1, b = 2" "p" "q" "\\sin^2(x)" "\\csc(x)")))))

(describe "ratex"
          (it "should auto-enable the minor mode only in supported major modes"
              (with-temp-buffer
                (setq major-mode 'org-mode)
                (expect (ratex--auto-enable-p) :not :to-be nil))
              (with-temp-buffer
                (setq major-mode 'text-mode)
                (expect (ratex--auto-enable-p) :to-be nil)))

          (it "should parse Org keyword values and apply them to enable or disable the minor mode"
              (with-temp-buffer
                (org-mode)
                (insert "#+ratex:\n")
                (expect (ratex--org-keyword-state) :to-be 'enable))
              (with-temp-buffer
                (org-mode)
                (insert "#+ratex: off\n")
                (expect (ratex--org-keyword-state) :to-be 'disable))
              (with-temp-buffer
                (org-mode)
                (insert "#+title: demo\n")
                (expect (ratex--org-keyword-state) :to-be nil)))

          (it "should auto-enable the minor mode only when Org keyword does not disable it"
              (with-temp-buffer
                (org-mode)
                (insert "#+ratex: nil\n")
                (expect (ratex--auto-enable-p) :to-be nil)))

          (it "should enable in supported buffers via global minor mode"
              (with-temp-buffer
                (setq major-mode 'markdown-mode)
                (let (enabled)
                  (spy-on 'ratex-mode :and-call-fake (lambda (&optional arg) (setq enabled arg)))
                  (ratex--maybe-enable)
                  (expect enabled :to-be 1))))

          (it "should enable minor mode if Org keyword specifies enable"
              (with-temp-buffer
                (org-mode)
                (insert "#+ratex: t\n")
                (let (enabled)
                  (spy-on 'ratex-mode :and-call-fake (lambda (&optional arg) (setq enabled arg)))
                  (ratex--apply-org-keyword)
                  (expect enabled :to-be 1))))

          (it "should disable minor mode if Org keyword specifies disable"
              (with-temp-buffer
                (org-mode)
                (insert "#+ratex: disabled\n")
                (let ((ratex-mode t)
                      disabled)
                  (spy-on 'ratex-mode :and-call-fake (lambda (&optional arg) (setq disabled arg)))
                  (ratex--apply-org-keyword)
                  (expect disabled :to-be -1)))))

(describe "ratex-overlays"
          (it "should detect a rendered overlay within its exact character range"
              (with-temp-buffer
                (insert "abcdef")
                (let ((ov (make-overlay 1 4)))
                  (overlay-put ov 'ratex-key "1:4:x")
                  (overlay-put ov 'ratex-image "IMG")
                  (setf (alist-get "1:4:x" ratex--overlays nil nil #'equal) ov))
                (goto-char 1)
                (expect (ratex-rendered-overlay-at-point-p) :not :to-be nil)
                (goto-char 3)
                (expect (ratex-rendered-overlay-at-point-p) :not :to-be nil)
                (goto-char 4)
                (expect (ratex-rendered-overlay-at-point-p) :to-be nil)))

          (it "should retrieve the correct fragment metadata from the overlay at point"
              (with-temp-buffer
                (insert "abcdef")
                (let ((ov (make-overlay 2 5))
                      (fragment '((begin . 2) (end . 5) (content . "x") (open . "\\(") (close . "\\)"))))
                  (overlay-put ov 'ratex-key "2:5:x")
                  (overlay-put ov 'ratex-image "IMG")
                  (overlay-put ov 'ratex-fragment fragment)
                  (setf (alist-get "2:5:x" ratex--overlays nil nil #'equal) ov))
                (goto-char 3)
                (let ((fragment (ratex-overlay-fragment-at-point)))
                  (expect (alist-get 'content fragment) :to-equal "x"))))

          (it "should ignore stale overlay references not matching the active table state"
              (with-temp-buffer
                (insert "abcdef")
                (let ((overlay (make-overlay 2 5)))
                  (overlay-put overlay 'ratex-key "stale")
                  (setf (alist-get "stale" ratex--overlays nil nil #'equal) (make-overlay 1 2))
                  (goto-char 3)
                  (expect (ratex-rendered-overlay-at-point-p) :to-be nil)
                  (delete-overlay overlay)))))

(describe "ratex-render bulk math fragment detection"
          (it "should detect multiple mathematical fragments in a single buffer"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b \\[y+1\\] c")
                (syntax-propertize (point-max))
                (let ((fragments (ratex-fragments-in-buffer)))
                  (expect (length fragments) :to-be 2)
                  (expect (mapcar (lambda (f) (alist-get 'content f)) fragments)
                          :to-equal '("x" "y+1")))))

          (it "should respect range limits when scanning a buffer"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b \\(y\\) c")
                (syntax-propertize (point-max))
                (let ((fragments (ratex-fragments-in-buffer 9 (point-max))))
                  (expect (length fragments) :to-be 1)
                  (expect (alist-get 'content (car fragments)) :to-equal "y")))))

(describe "ratex-render rendering coordination"
          (it "should queue visible fragments for rendering while excluding the active fragment"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b \\(y\\) c")
                (syntax-propertize (point-max))
                (goto-char 6)
                (let* ((fragments (ratex-fragments-in-buffer))
                       (active (ratex-fragment-at-point))
                       (targets (ratex--fragments-to-render fragments active)))
                  (expect (length fragments) :to-be 2)
                  (expect (length targets) :to-be 1)
                  (expect (alist-get 'content (car targets)) :to-equal "y"))))

          (it "should render all non-active previews when refreshing"
              (with-temp-buffer
                (latex-mode)
                (ratex-reset-buffer-state)
                (insert "a \\(x\\) b \\(y\\) c")
                (syntax-propertize (point-max))
                (goto-char 6)
                (let (rendered)
                  (spy-on 'ratex-render-math-batch-async :and-call-fake
                          (lambda (math-strings _cb)
                            (setq rendered (append rendered math-strings))))
                  (ratex-refresh-previews)
                  (expect rendered :to-equal '("y")))))

          (it "should render all previews including active when include-active is non-nil"
              (with-temp-buffer
                (latex-mode)
                (ratex-reset-buffer-state)
                (insert "a \\(x\\) b \\(y\\) c")
                (syntax-propertize (point-max))
                (goto-char 6)
                (let (rendered)
                  (spy-on 'ratex-render-math-batch-async :and-call-fake
                          (lambda (math-strings _cb)
                            (setq rendered (append rendered math-strings))))
                  (ratex-refresh-previews t)
                  (expect (sort rendered #'string<) :to-equal '("x" "y")))))

          (it "should render all missing fragments in a single batch when refreshing"
              (with-temp-buffer
                (latex-mode)
                (ratex-reset-buffer-state)
                (let (rendered)
                  (insert "\\(a\\) \\(b\\) \\(c\\)")
                  (syntax-propertize (point-max))
                  (setq-local ratex-mode t)
                  (spy-on 'ratex-render-math-batch-async :and-call-fake
                          (lambda (math-strings _cb)
                            (setq rendered (append rendered math-strings))))
                  (ratex-refresh-previews t)
                  (expect (sort rendered #'string<) :to-equal '("a" "b" "c"))))))

(describe "ratex--effective-color"
          (it "should resolve default color to frame foreground color or black"
              (let ((ratex-color "default")
                    (expected (or (frame-parameter nil 'foreground-color)
                                  (face-attribute 'default :foreground nil t)
                                  "black")))
                (expect (ratex--effective-color) :to-equal expected)))

          (it "should resolve default color to frame foreground color when set"
              (let ((ratex-color "default"))
                (spy-on 'frame-parameter :and-return-value "red")
                (expect (ratex--effective-color) :to-equal "red")))

          (it "should return explicit color when ratex-color is set to white or hex"
              (let ((ratex-color "white"))
                (expect (ratex--effective-color) :to-equal "white"))
              (let ((ratex-color "#123456"))
                (expect (ratex--effective-color) :to-equal "#123456"))))

(describe "ratex-render cache key generation"
          (it "should generate different cache keys when font size changes"
              (with-temp-buffer
                (latex-mode)
                (insert "\\(x\\)")
                (syntax-propertize (point-max))
                (let* ((fragment (car (ratex-fragments-in-buffer)))
                       (ratex-font-size 16.0)
                       (key-a (ratex--cache-key fragment))
                       (ratex-font-size 20.0)
                       (key-b (ratex--cache-key fragment)))
                  (expect key-a :not :to-equal key-b))))

          (it "should generate different cache keys when formula color changes"
              (with-temp-buffer
                (latex-mode)
                (insert "\\(x\\)")
                (syntax-propertize (point-max))
                (let* ((fragment (car (ratex-fragments-in-buffer)))
                       (ratex-color "white")
                       (key-a (ratex--cache-key fragment))
                       (ratex-color "#123456")
                       (key-b (ratex--cache-key fragment)))
                  (expect key-a :not :to-equal key-b)))))

(describe "ratex-render error handling"
          (it "should display render errors in error-indicative text overlays"
              (with-temp-buffer
                (latex-mode)
                (insert "\\(\\bad{\\)")
                (syntax-propertize (point-max))
                (let* ((fragment (car (ratex-fragments-in-buffer)))
                       (fragment-key (ratex--fragment-key fragment)))
                  (ratex--display-response
                   fragment-key
                   fragment
                   '((ok . :false) (error . "parse error: expected } <and>")))
                  (let ((ov (alist-get fragment-key ratex--overlays nil nil #'equal)))
                    (expect ov :not :to-be nil)
                    (expect (overlay-get ov 'display) :to-equal (propertize " [RaTeX Error] " 'face 'error))
                    (expect (overlay-get ov 'help-echo) :to-equal "RaTeX render failed: parse error: expected } <and>"))))))

(describe "ratex-render preview initialisation and tracking"
          (it "should render all previews on initialisation then hide the active fragment overlay"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b")
                (syntax-propertize (point-max))
                (goto-char 5)
                (let (include-active removed-key)
                  (spy-on 'ratex-refresh-previews :and-call-fake
                          (lambda (&optional include)
                            (setq include-active include)))
                  (spy-on 'ratex--remove-overlay :and-call-fake
                          (lambda (key)
                            (setq removed-key key)))
                  (ratex-initialize-previews)
                  (expect include-active :not :to-be nil)
                  (expect removed-key :to-equal "3:8:x")
                  (expect (alist-get 'content ratex--active-fragment) :to-equal "x"))))

          (it "should hide overlays when the cursor enters a fragment and render them when it leaves"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b")
                (syntax-propertize (point-max))
                (let (removed ensured)
                  (setq-local ratex-mode t)
                  (ratex-reset-buffer-state)
                  (setq-local ratex--active-fragment nil)
                  (spy-on 'ratex--remove-overlay :and-call-fake
                          (lambda (key)
                            (push key removed)))
                  (spy-on 'ratex--render-batch :and-call-fake
                          (lambda (fragments)
                            (dolist (f fragments)
                              (push (alist-get 'content f) ensured))))
                  (goto-char 5)
                  (ratex-handle-post-command)
                  (expect removed :to-equal '("3:8:x"))
                  (expect ensured :to-be nil)
                  (setq removed nil)
                  (goto-char 9)
                  (ratex-handle-post-command)
                  (expect removed :to-be nil)
                  (expect ensured :to-equal '("x")))))

          (it "should ignore cursor command actions when live edits are made inside the same active fragment"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b")
                (syntax-propertize (point-max))
                (goto-char 4)
                (setq-local ratex-mode t)
                (ratex-reset-buffer-state)
                (setq-local ratex--active-fragment (ratex-fragment-at-point))
                (insert "y")
                (syntax-propertize (point-max))
                (let (removed ensured)
                  (spy-on 'ratex--remove-overlay :and-call-fake
                          (lambda (key)
                            (push key removed)))
                  (spy-on 'ratex--render-batch :and-call-fake
                          (lambda (fragments)
                            (dolist (f fragments)
                              (push (alist-get 'content f) ensured))))
                  (ratex-handle-post-command)
                  (expect removed :to-be nil)
                  (expect ensured :to-be nil))))

          (it "should expand the inline overlay fallback when moving point inside a rendered formula"
              (with-temp-buffer
                (latex-mode)
                (insert "\\(x\\)z")
                (syntax-propertize (point-max))
                (let ((fragment '((begin . 1) (end . 6) (content . "x") (open . "\\(") (close . "\\)")))
                      ensured)
                  (setq-local ratex-mode t)
                  (ratex-reset-buffer-state)
                  (setq-local ratex--active-fragment nil)
                  (let ((ov (make-overlay 1 6)))
                    (overlay-put ov 'ratex-key "1:6:x")
                    (overlay-put ov 'ratex-image "IMG")
                    (overlay-put ov 'ratex-fragment fragment)
                    (setf (alist-get "1:6:x" ratex--overlays nil nil #'equal) ov))
                  (goto-char 3)
                  (spy-on 'ratex-fragment-at-point :and-return-value nil)
                  (spy-on 'ratex--render-batch :and-call-fake
                          (lambda (fragments)
                            (dolist (f fragments)
                              (push (alist-get 'content f) ensured))))
                  (ratex-handle-post-command)
                  (expect (ratex-rendered-overlay-at-point-p) :to-be nil)
                  (expect (alist-get 'content ratex--active-fragment) :to-equal "x")
                  (goto-char 7)
                  (ratex-handle-post-command)
                  (expect ensured :to-equal '("x")))))

          (it "should call ratex-enter-fragment-hook with fragment and cached image when entering a fragment"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b")
                (syntax-propertize (point-max))
                (setq-local ratex-mode t)
                (ratex-reset-buffer-state)
                (let* ((fragment (car (ratex-fragments-in-buffer)))
                       (cache-key (ratex--cache-key fragment))
                       (mock-img (list 'image :type 'svg :data "<svg/>"))
                       called-args)
                  (setf (alist-get cache-key ratex--render-cache nil nil #'equal) '((ok . t) (svg . "<svg/>")))
                  (spy-on 'ratex--image-from-response :and-return-value mock-img)
                  (add-hook 'ratex-enter-fragment-hook
                            (lambda (frag img)
                              (setq called-args (list frag img)))
                            nil t)
                  (goto-char 5)
                  (ratex-handle-post-command)
                  (expect (car called-args) :to-equal fragment)
                  (expect (cadr called-args) :to-equal mock-img))))

          (it "should call ratex-enter-fragment-hook with nil image when fragment is not cached"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b")
                (syntax-propertize (point-max))
                (setq-local ratex-mode t)
                (ratex-reset-buffer-state)
                (let* ((fragment (car (ratex-fragments-in-buffer)))
                       called-args)
                  (add-hook 'ratex-enter-fragment-hook
                            (lambda (frag img)
                              (setq called-args (list frag img)))
                            nil t)
                  (goto-char 5)
                  (ratex-handle-post-command)
                  (expect (car called-args) :to-equal fragment)
                  (expect (cadr called-args) :to-be nil))))

          (it "should call ratex-leave-fragment-hook with the exited fragment when point leaves"
              (with-temp-buffer
                (latex-mode)
                (insert "a \\(x\\) b")
                (syntax-propertize (point-max))
                (setq-local ratex-mode t)
                (ratex-reset-buffer-state)
                (goto-char 5)
                (ratex-handle-post-command)
                (let ((fragment ratex--active-fragment)
                      exited-frag)
                  (add-hook 'ratex-leave-fragment-hook
                            (lambda (frag)
                              (setq exited-frag frag))
                            nil t)
                  (spy-on 'ratex--render-batch :and-return-value nil)
                  (goto-char 9)
                  (ratex-handle-post-command)
                  (expect exited-frag :to-equal fragment)))))

(describe "ratex-render process coordination"
          (it "should process multiple formulas in a single async render call"
              (with-temp-buffer
                (latex-mode)
                (insert "\\(A\\) xx \\(B\\)")
                (syntax-propertize (point-max))
                (let* ((fragments (ratex-fragments-in-buffer))
                       (first (nth 0 fragments))
                       (second (nth 1 fragments))
                       (first-key (ratex--fragment-key first))
                       (second-key (ratex--fragment-key second))
                       (request-count 0)
                       passed-strings
                       callback
                       seen)
                  (setq-local ratex-mode t)
                  (ratex-reset-buffer-state)
                  (spy-on 'ratex-render-math-batch-async :and-call-fake
                          (lambda (math-strings cb)
                            (setq request-count (1+ request-count))
                            (setq passed-strings math-strings)
                            (setq callback cb)))
                  (spy-on 'ratex--display-if-visible :and-call-fake
                          (lambda (fragment-key _fragment _response)
                            (push fragment-key seen)))
                  (ratex--render-batch fragments)
                  (expect request-count :to-be 1)
                  (expect passed-strings :to-equal '("A" "B"))
                  (funcall callback '("<svg1/>" "<svg2/>"))
                  (expect (sort seen #'string<)
                          :to-equal (sort (list first-key second-key) #'string<))))))

(describe "ratex-render-math-batch-async"
          (it "should pass --color argument in make-process command list"
              (let ((ratex-color "#123456")
                    passed-cmd)
                (spy-on 'make-process :and-call-fake
                        (lambda (&rest args)
                          (setq passed-cmd (plist-get args :command))
                          nil))
                (spy-on 'process-send-string :and-return-value nil)
                (spy-on 'process-send-eof :and-return-value nil)
                (ratex-render-math-batch-async '("x") (lambda (_svgs) nil))
                (expect (member "--color" passed-cmd) :not :to-be nil)
                (expect (cadr (member "--color" passed-cmd)) :to-equal "#123456"))))

(defun ratex-test--activate-mode (mode)
  "Activate MODE in the current buffer, falling back if not installed."
  (when (and (eq mode 'markdown-mode)
             (not (fboundp 'markdown-mode)))
    (require 'markdown-mode nil t))
  (let ((inhibit-message t))
    (if (fboundp mode)
        (funcall mode)
      (setq major-mode mode))))

(defun ratex-test--contents (text &optional mode)
  "Return math fragment content strings detected for TEXT in MODE."
  (with-temp-buffer
    (ratex-test--activate-mode (or mode 'latex-mode))
    (insert text)
    (mapcar (lambda (f) (alist-get 'content f))
            (ratex-fragments-in-buffer))))

(describe "ratex-math-detect Group 1: single and double dollar boundaries"
          (it "should reject trailing/spaced currency, word-attached openers, and regex anchors"
              (dolist (text '("costs 5$ and 10$"
                              "5$, 10$"
                              "costs $ 5 and $ 10"
                              "end $ and end $"
                              "foo$bar$"
                              "/^foo$/ and /^bar$/"))
                (expect (ratex-test--contents text) :to-equal nil)))

          (it "should reject POSIX shell variables and command substitution while keeping braced/paren LaTeX"
              (dolist (text '("${HOME}/${USER}"
                              "${a}${b}"
                              "$HOME/${USER}"
                              "$HOME/$USER"
                              "${HOME:-default}/${USER:-root}"
                              "${arr[0]}/${arr[1]}"
                              "$(cmd1)/$(cmd2)"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "${a}^{2}$") :to-equal '("{a}^{2}"))
              (expect (ratex-test--contents "$(x+1)$") :to-equal '("(x+1)")))

          (it "should allow CJK text, Markdown underscore emphasis, and English suffixes around single dollars"
              (expect (ratex-test--contents "设$x=1$则$y=2$") :to-equal '("x=1" "y=2"))
              (expect (ratex-test--contents "日本語$x^2$テスト") :to-equal '("x^2"))
              (expect (ratex-test--contents "设$x=1$，则$y=2$。") :to-equal '("x=1" "y=2"))
              (expect (ratex-test--contents "_$x$_") :to-equal '("x"))
              (expect (ratex-test--contents "the $n$th term") :to-equal '("n"))
              (expect (ratex-test--contents "all $x$s") :to-equal '("x")))

          (it "should enforce Pandoc inner whitespace rules on single dollars while allowing multiline expressions"
              (dolist (text '("$\nx\n$"
                              "$x\n$"
                              "$x $"
                              "$ x $"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "$x +\ny$") :to-equal '("x +\ny")))

          (it "should reject empty and whitespace-only math fragments across all delimiters"
              (dolist (text '("$ $"
                              "$\t$"
                              "$$$$"
                              "$$ $$"
                              "$$\n$$"
                              "\\(\\)"
                              "\\[\\]"))
                (expect (ratex-test--contents text) :to-equal nil)))

          (it "should handle dollar runs, unclosed spaced dollars before $$, and adjacent mixes"
              (dolist (text '("$$$x$$$"
                              "$$$$x$$$$"
                              "$$$x$"
                              "\\$$x$$"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "foo $ a $$b$$") :to-equal '("b"))
              (expect (ratex-test--contents "foo $ 5\n$$b$$") :to-equal '("b"))
              (expect (ratex-test--contents "$a$$b$") :to-equal '("a" "b"))
              (expect (ratex-test--contents "$$a$$$$b$$") :to-equal '("a" "b"))
              (expect (ratex-test--contents "$$a$$$b$") :to-equal '("a" "b"))
              (expect (ratex-test--contents "$a$$$b$$") :to-equal '("a" "b"))))

(describe "ratex-math-detect Group 2: brackets, angle brackets, Unicode, intervals, and text boxes"
          (it "should block crossing angle brackets, HTML tags, and autolinks without breaking prose inequalities"
              (dolist (text '("<$><$>"
                              "<$> <$>"
                              "<$$><$$>"
                              "<\\(><\\)>"
                              "<\\[><\\]>"
                              "<\\begin{align}><\\end{align}>"
                              "<span>$</span><span>$</span>"
                              "<https://ex.com/a$> <https://ex.com/b$>"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "<span>$x+1$</span>") :to-equal '("x+1"))
              (expect (ratex-test--contents "<span>$x > 0$</span>") :to-equal '("x > 0"))
              (expect (ratex-test--contents "For p <0.05, $z > 1.96$") :to-equal '("z > 1.96"))
              (expect (ratex-test--contents "When x <y then $z > 0$") :to-equal '("z > 0"))
              (expect (ratex-test--contents "values <0 give $x > 0$") :to-equal '("x > 0"))
              (expect (ratex-test--contents "Unclosed <foo and $x > 0$") :to-equal '("x > 0"))
              (expect (ratex-test--contents "if x < y then $z > 0$") :to-equal '("z > 0"))
              (expect (ratex-test--contents "a <- $z > 0$") :to-equal '("z > 0"))
              (expect (ratex-test--contents "x < y and $z$ > w") :to-equal '("z")))

          (it "should block crossing Unicode, CJK, German, and reversed guillemet paired delimiters"
              (dolist (text '("\uff08$\uff09\uff08$\uff09"
                              "\u3010$\u3011\u3010$\u3011"
                              "\u300c$\u300d\u300c$\u300d"
                              "\u27e8$\u27e9\u27e8$\u27e9"
                              "\u201e$\u201c\u201e$\u201c"
                              "\u00bb$\u00ab\u00bb$\u00ab"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "\u201e$x+1$\u201c") :to-equal '("x+1")))

          (it "should reject all interleaved bracket permutations across all five math block types"
              (let ((pairs '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\})))
                    (delims '(("$" . "$") ("$$" . "$$") ("\\(" . "\\)") ("\\[" . "\\]")
                              ("\\begin{align}" . "\\end{align}"))))
                (dolist (p1 pairs)
                  (dolist (p2 pairs)
                    (unless (equal p1 p2)
                      (dolist (d delims)
                        (let ((s (format "%c%s%c%c%s%c"
                                         (car p1) (car d) (cdr p2) (car p2) (cdr d) (cdr p1))))
                          (expect (ratex-test--contents s) :to-equal nil)))))))
              (expect (ratex-test--contents "($[1, 2) foo$]") :to-equal nil))

          (it "should prevent cross-match escapes, shallow lookahead bypasses, deep-pop truncation, and blank-line escapes"
              (dolist (text '("($[)$]"
                              "($[) x$"
                              "($$[) $$"
                              "(\\([) \\)"
                              "[$$(] $$"
                              "foo $a ({$ b)"
                              "foo $$a ({$$ b)"
                              "foo \\(a ({ \\) b)"
                              "$a ({b)$}"
                              "$$a ({b)$$}"
                              "({) $$a} $$"
                              "{\nintro\n\n$$\n}\nand $$"
                              "(\nintro\n\n\\(a) b\\)"
                              "{\nintro\n\n$a} b$"
                              "foo \\[ a (\n\\]\n\n)"))
                (expect (ratex-test--contents text) :to-equal nil)))

          (it "should support Bourbaki half-open intervals and Round-2 parens-wrapped intervals followed by brackets"
              (expect (ratex-test--contents "$]0, 1[$ and $]2, 3[$") :to-equal '("]0, 1[" "]2, 3["))
              (expect (ratex-test--contents "$$]0, 1[$$ and $$]2, 3[$$") :to-equal '("]0, 1[" "]2, 3["))
              (expect (ratex-test--contents "$[0, 1[$ and $]2, 3]$") :to-equal '("[0, 1[" "]2, 3]"))
              (expect (ratex-test--contents "$[0, 1[$ and $(0, 1]$") :to-equal '("[0, 1[" "(0, 1]"))
              (expect (ratex-test--contents "$$[0, 1[$$\n\nAnd $$]2, 3]$$") :to-equal '("[0, 1[" "]2, 3]"))
              (expect (ratex-test--contents "\\([0, 1[\\) and \\(]2, 3]\\)") :to-equal '("[0, 1[" "]2, 3]"))
              (expect (ratex-test--contents "Interval $[0, 1[$ and text \"]\"") :to-equal '("[0, 1["))
              (expect (ratex-test--contents "Interval $[0, 1[$ and text ']'") :to-equal '("[0, 1["))
              (expect (ratex-test--contents "$[a, [b]]$") :to-equal '("[a, [b]]"))
              (expect (ratex-test--contents "$[a, [b$]") :to-equal nil)
              (expect (ratex-test--contents "($[0, 1)$) and $(0, 1]$") :to-equal '("[0, 1)" "(0, 1]"))
              (expect (ratex-test--contents "($[0, 1)$) and `]`") :to-equal '("[0, 1)")))

          (it "should treat sized delimiters (\\big*, \\middle, multiline \\left) as atomic inside parens"
              (expect (ratex-test--contents "($\\big( x$)") :to-equal '("\\big( x"))
              (expect (ratex-test--contents "($\\big. x \\big)$)") :to-equal '("\\big. x \\big)"))
              (expect (ratex-test--contents "($\\bigl( a \\bigr.$)") :to-equal '("\\bigl( a \\bigr."))
              (expect (ratex-test--contents "($\\left( a \\middle) b \\right]$)")
                      :to-equal '("\\left( a \\middle) b \\right]"))
              (expect (ratex-test--contents "($\\left\n( a \\right.$)")
                      :to-equal '("\\left\n( a \\right.")))

          (it "should support nested math in \\text boxes while enforcing all outer-stack barriers"
              (expect (ratex-test--contents "$\\text{a $b$ c}$") :to-equal '("\\text{a $b$ c}"))
              (dolist (text '("($\\text{$) ($}$)"
                              "'$\\text{' '}$'"
                              "\u201c$\\text{\u201d \u201c}$\u201d"
                              "\uff08$\\text{\uff09\uff08}$\uff09"
                              "\\begin{itemize}$\\text{\\end{itemize}\\begin{itemize}}$\\end{itemize}"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "<span>$\\text{</span><span>}$</span>" 'markdown-mode)
                      :to-equal nil)))

(describe "ratex-math-detect Group 3: speech quotes, apostrophes, and math primes"
          (it "should prevent quoted delimiters inside math from bypassing enclosing containers"
              (dolist (text '("($\" ) (\"$)"
                              "($$\" ) (\"$$)"
                              "(\\(\" ) (\"\\))"
                              "({$\" } {\"$})"
                              "($' ) ('$)"
                              "($` ) (`$)"))
                (expect (ratex-test--contents text) :to-equal nil)))

          (it "should detect multi-prime and grouped-prime derivatives including inside quoted prose"
              (expect (ratex-test--contents "$f''(x)$ and $g''(x)$") :to-equal '("f''(x)" "g''(x)"))
              (expect (ratex-test--contents "$$f''(x)$$ and $$g''(x)$$") :to-equal '("f''(x)" "g''(x)"))
              (expect (ratex-test--contents "\\(f''(x)\\) and \\(g''(x)\\)") :to-equal '("f''(x)" "g''(x)"))
              (expect (ratex-test--contents "($f''(x)$) and ($g''(x)$)") :to-equal '("f''(x)" "g''(x)"))
              (expect (ratex-test--contents "$(f+g)'(x)$ and $(h+k)'(x)$")
                      :to-equal '("(f+g)'(x)" "(h+k)'(x)"))
              (expect (ratex-test--contents "$\\vec{x}'$ and $\\vec{y}'$")
                      :to-equal '("\\vec{x}'" "\\vec{y}'"))
              (expect (ratex-test--contents "$f^{'}$ and $g^{'}$") :to-equal '("f^{'}" "g^{'}"))
              (expect (ratex-test--contents "$f''''(x)$ and $g''''(x)$")
                      :to-equal '("f''''(x)" "g''''(x)"))
              (expect (ratex-test--contents
                       "\\begin{align}\nf''(x) = 0\n\\end{align}\nThe value '0' is zero.")
                      :to-equal '("\\begin{align}\nf''(x) = 0\n\\end{align}"))
              (expect (ratex-test--contents "'He said $f' = 0$'") :to-equal '("f' = 0"))
              (expect (ratex-test--contents "'He said $f'$'") :to-equal '("f'"))
              (expect (ratex-test--contents "'$f'$'") :to-equal '("f'"))
              (expect (ratex-test--contents "'He said $f', g'$'") :to-equal '("f', g'"))
              (expect (ratex-test--contents "``$f''(x)$''") :to-equal '("f''(x)")))

          (it "should detect valid math fully contained inside straight double and single prose quotes"
              (expect (ratex-test--contents "He said \"the formula is $x+1$.\"") :to-equal '("x+1"))
              (expect (ratex-test--contents "He said 'the formula is $x+1$.'") :to-equal '("x+1"))
              (expect (ratex-test--contents "She asked \"is \\(x > 0\\) true?\"") :to-equal '("x > 0"))
              (expect (ratex-test--contents "\"$x+1$\"") :to-equal '("x+1"))
              (expect (ratex-test--contents "\"$$x+1$$\"") :to-equal '("x+1"))
              (expect (ratex-test--contents "\"\\(x+1\\)\"") :to-equal '("x+1"))
              (expect (ratex-test--contents "\"\\[x+1\\]\"") :to-equal '("x+1"))
              (expect (ratex-test--contents "\"\\begin{align}x\\end{align}\"")
                      :to-equal '("\\begin{align}x\\end{align}"))
              (expect (ratex-test--contents "'He said $f'(x)$'") :to-equal '("f'(x)")))

          (it "should handle possessives, leading apostrophes, inch marks, babel shorthands, and paragraph-bounded quotes"
              (expect (ratex-test--contents "$f$'s value is $x+1$ and $g$'s value is $y+2$")
                      :to-equal '("f" "x+1" "g" "y+2"))
              (expect (ratex-test--contents "(A)'s $x+1$ and (B)'s $y+2$") :to-equal '("x+1" "y+2"))
              (expect (ratex-test--contents "'tis $x$ and 'twas $y$") :to-equal '("x" "y"))
              (expect (ratex-test--contents "in the '90s $x$ and '00s $y$") :to-equal '("x" "y"))
              (expect (ratex-test--contents "5\" pipe has $x+1$ and 3\" pipe") :to-equal '("x+1"))
              (expect (ratex-test--contents "Gr\"o\\ss e $x+1$ und L\"ange") :to-equal '("x+1"))
              (expect (ratex-test--contents "The symbol $\"$ means \"quote\" and $x$")
                      :to-equal '("\"" "x"))
              (expect (ratex-test--contents "(5)\" pipe has $x+1$ and \"$\" \"$\"")
                      :to-equal '("x+1"))
              (expect (ratex-test--contents
                       "\"unclosed para 1\n\nFormula $\\text{\"a\"}$ here.\n\nHe said \"hi\".")
                      :to-equal '("\\text{\"a\"}"))
              (expect (ratex-test--contents "``unclosed quote\n\nLater $f''(x)$ here.")
                      :to-equal '("f''(x)"))
              (expect (ratex-test--contents "(unclosed para 1\n\nFormula $\\text{1) } x$ here.")
                      :to-equal '("\\text{1) } x"))
              (dolist (text '("5\" pipe \"$\"\"$\""
                              "\"foo\n\nbar $\" and \"$ baz\""
                              "\"foo\n\nbar $$\" and \"$$ baz\""
                              "\"unclosed para 1\n\n\"$\" \"$\""
                              "set $a and \"$b\" and 5\""
                              "set $a and '$b' and students' work"
                              "foo'$' bar '$'"
                              "'$a''$b'"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "'$$a' and $$b$$") :to-equal '("b"))))

(describe "ratex-math-detect Group 4: backticks, TeX quotes, and fenced code blocks"
          (it "should distinguish TeX quotes from Markdown backticks outside and inside math"
              (expect (ratex-test--contents "``hello'' $x+1$ ``world''") :to-equal '("x+1"))
              (expect (ratex-test--contents "`hello' $x+1$ `world'") :to-equal '("x+1"))
              (expect (ratex-test--contents "$\\text{``foo''}$ and $\\text{``bar''}$")
                      :to-equal '("\\text{``foo''}" "\\text{``bar''}"))
              (expect (ratex-test--contents "$\\text{``foo''}$ and $\\text{``bar''}$" 'markdown-mode)
                      :to-equal '("\\text{``foo''}" "\\text{``bar''}"))
              (expect (ratex-test--contents "$\\text{say ``hi''}$ and $\\text{say ``bye''}$"
                                            'markdown-mode)
                      :to-equal '("\\text{say ``hi''}" "\\text{say ``bye''}"))
              (expect (ratex-test--contents "$\\text{say ``hi''}$ and $\\text{say ``bye''}$"
                                            'org-mode)
                      :to-equal '("\\text{say ``hi''}" "\\text{say ``bye''}"))
              (expect (ratex-test--contents "$\\text{`x'}$ is like `y` and $z$")
                      :to-equal '("\\text{`x'}" "z"))
              (expect (ratex-test--contents "``$a'' ``$b''") :to-equal nil))

          (it "should handle CommonMark fenced code blocks, tilde fences, blockquoted fences, and BOL inline spans"
              (dolist (text '("```latex\n% ```\n$x+1$\n```"
                              "```\n```notclose\n$x+1$\n```"
                              "```\n$x+1$\n````"
                              "````\n$x+1$\n`````"
                              "~~~\n$x+1$\n~~~"
                              "~~~~bash\necho hi\n\n$x+1$\n~~~~"
                              "> ```\n> foo\n\n> $x+1$\n> ```"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "```$x+1$```" 'markdown-mode) :to-equal nil)
              (expect (ratex-test--contents "~~~$x+1$~~~" 'markdown-mode) :to-equal nil))

          (it "should not let inline backticks trigger HTML comments or opaque LaTeX environments in Markdown"
              (expect (ratex-test--contents "Use `<!--` ... $x+1$ ... `-->`" 'markdown-mode)
                      :to-equal '("x+1"))
              (expect (ratex-test--contents "`\\begin{verbatim}` $x+1$ `\\end{verbatim}`"
                                            'markdown-mode)
                      :to-equal '("x+1"))))

(describe "ratex-math-detect Group 5: environments, bounded \\( / \\[, and nesting"
          (it "should apply a three-way taxonomy to \\begin{ENV} blocks (math, opaque, transparent)"
              (expect (ratex-test--contents "\\begin{document}\nHello $x+1$ world.\n\\end{document}")
                      :to-equal '("x+1"))
              (expect (ratex-test--contents "\\begin{itemize}\n\\item $x+1$\n\\end{itemize}")
                      :to-equal '("x+1"))
              (expect (ratex-test--contents
                       "\\begin{theorem}\nFor all $x$, $x^2 \\ge 0$.\n\\end{theorem}")
                      :to-equal '("x" "x^2 \\ge 0"))
              (expect (ratex-test--contents "\\begin{verbatim}\n$x+1$\n\\end{verbatim}")
                      :to-equal nil)
              (expect (ratex-test--contents "\\begin{lstlisting}\n$x+1$\n\\end{lstlisting}")
                      :to-equal nil)
              (expect (ratex-test--contents
                       "\\begin{itemize}\\item $a\\end{itemize}\\begin{itemize}\\item $b\\end{itemize}")
                      :to-equal nil))

          (it "should respect dynamically let-bound ratex-math-environments and ratex-opaque-environments"
              (with-temp-buffer
                (latex-mode)
                (insert "\\begin{mymath}\nx = 1\n\\end{mymath}")
                (expect (ratex-fragments-in-buffer) :to-equal nil)
                (let ((ratex-math-environments (cons "mymath" ratex-math-environments)))
                  (expect (mapcar (lambda (f) (alist-get 'content f))
                                  (ratex-fragments-in-buffer))
                          :to-equal '("\\begin{mymath}\nx = 1\n\\end{mymath}")))
                (expect (ratex-fragments-in-buffer) :to-equal nil))
              (with-temp-buffer
                (latex-mode)
                (insert "\\begin{myverb}\n$x+1$\n\\end{myverb}")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("x+1"))
                (let ((ratex-opaque-environments (cons "myverb" ratex-opaque-environments)))
                  (expect (ratex-fragments-in-buffer) :to-equal nil))
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer))
                        :to-equal '("x+1"))))

          (it "should bound unclosed \\( and \\[ across paragraphs and avoid raw nested $\\(x\\)$"
              (expect (ratex-test--contents "\\( unclosed here\n\nNext para: \\(x + 1\\)")
                      :to-equal '("x + 1"))
              (expect (ratex-test--contents "\\( unclosed \\(x + 1\\)") :to-equal '("x + 1"))
              (expect (ratex-test--contents "\\[ unclosed here\n\nNext para: \\[x + 1\\]")
                      :to-equal '("x + 1"))
              (expect (ratex-test--contents "$\\(x\\)$") :to-equal '("x")))

          (it "should ignore %-commented \\end{ENV} inside math environments in Markdown and Org modes"
              (let ((text "\\begin{align}\n% \\end{align}\na &= b\n\\end{align}"))
                (expect (ratex-test--contents text 'markdown-mode) :to-equal (list text))
                (expect (ratex-test--contents text 'org-mode) :to-equal (list text)))))

(describe "ratex-math-detect Group 6: mode-specific comments, verbatim, and prog-mode"
          (it "should exclude LaTeX % comments, \\verb, and \\lstinline without breaking control words"
              (expect (ratex-test--contents "% comment $x+1$\n$y+2$") :to-equal '("y+2"))
              (expect (ratex-test--contents "% \"comment\n$x+1$\n% \"end") :to-equal '("x+1"))
              (expect (ratex-test--contents "% `comment\n$x+1$\n% `end") :to-equal '("x+1"))
              (expect (ratex-test--contents "\\begin{align}\n% \\end{align}\na &= b\n\\end{align}")
                      :to-equal '("\\begin{align}\n% \\end{align}\na &= b\n\\end{align}"))
              (expect (ratex-test--contents "\\[\nx % \\]\n+ 1\n\\]")
                      :to-equal '("\nx % \\]\n+ 1\n"))
              (expect (ratex-test--contents "$$\nx % $$\n+ 1\n$$")
                      :to-equal '("\nx % $$\n+ 1\n"))
              (expect (ratex-test--contents "(\\begin{align}\na &= b % )\n\\end{align})")
                      :to-equal '("\\begin{align}\na &= b % )\n\\end{align}"))
              (expect (ratex-test--contents
                       "\\begin{align}\na &= b % 'unclosed\n\\end{align}\n'after'")
                      :to-equal '("\\begin{align}\na &= b % 'unclosed\n\\end{align}"))
              (expect (ratex-test--contents "$$\nx % \"quote\n+ 1\n$$\n\"after\"")
                      :to-equal '("\nx % \"quote\n+ 1\n"))
              (dolist (text '("\\verb|$| \\verb|$|"
                              "\\verb+$x+1$+"
                              "\\verb*a$x+1$a"
                              "\\lstinline|$x+1$|"
                              "\\lstinline[language=sh]|$x+1$|"))
                (expect (ratex-test--contents text) :to-equal nil))
              (expect (ratex-test--contents "\\verbose{$x+1$} or foo") :to-equal '("x+1"))
              (expect (ratex-test--contents "\\verbdef{$x+1$}d") :to-equal '("x+1"))
              (expect (ratex-test--contents "\\lstinlinefoo{$x+1$}f") :to-equal '("x+1")))

          (it "should handle Org verbatim, blocks, comments, tables, and embedded LaTeX without breaking math"
              (dolist (text '("=$x$="
                              "~$x$~"
                              "=$= and =$="
                              "~$~ and ~$~"
                              "#+begin_src bash\n$x+1$\n#+end_src\n"
                              "#+begin_verbatim\n$x+1$\n#+end_verbatim\n"
                              "#+begin_example\n$x+1$\n#+end_example\n"
                              "#+begin_comment\n$x+1$\n#+end_comment\n"
                              ": $x+1$\n"
                              "src_bash{echo $a$}"
                              "| $ | $ |"))
                (expect (ratex-test--contents text 'org-mode) :to-equal nil))
              (expect (ratex-test--contents "# comment $x+1$\n$y+2$" 'org-mode) :to-equal '("y+2"))
              (expect (ratex-test--contents "Issue #1 is $x+1$ and #2 is $y+2$" 'org-mode)
                      :to-equal '("x+1" "y+2"))
              (expect (ratex-test--contents "#+begin_src latex\n% $x+1$\n$y+2$\n#+end_src\n" 'org-mode)
                      :to-equal '("y+2"))
              (expect (ratex-test--contents "#+begin_src latex\n$a ~x~ b$\n#+end_src\n" 'org-mode)
                      :to-equal '("a ~x~ b"))
              (expect (ratex-test--contents "$x =1$ and $y= 2$" 'org-mode)
                      :to-equal '("x =1" "y= 2"))
              (expect (ratex-test--contents "$a ~x~ b$" 'org-mode) :to-equal '("a ~x~ b"))
              (expect (ratex-test--contents "$a ~x$ and $y~ b$" 'org-mode)
                      :to-equal '("a ~x" "y~ b"))
              (expect (ratex-test--contents "The value $|x|$ is positive" 'org-mode)
                      :to-equal '("|x|"))
              (expect (ratex-test--contents "\\begin{align}\nf\n : X \\to Y\n\\end{align}" 'org-mode)
                      :to-equal '("\\begin{align}\nf\n : X \\to Y\n\\end{align}")))

          (it "should handle HTML comments and literal percent signs in Markdown"
              (expect (ratex-test--contents "<!-- $x+1$ -->" 'markdown-mode) :to-equal nil)
              (expect (ratex-test--contents "<!-- \"unclosed --> $x+1$ <!-- \" -->" 'markdown-mode)
                      :to-equal '("x+1"))
              (expect (ratex-test--contents "50% of $x$ is 10% of $y$" 'markdown-mode)
                      :to-equal '("x" "y")))

          (it "should disable detection in prog-mode by default and respect ratex-detect-in-prog-mode"
              (dolist (text '("echo ${a}/${b} $$ $$"
                              "echo $$ and $$"
                              "echo $a:$b"
                              "echo $$foo$$"))
                (expect (ratex-test--contents text 'sh-mode) :to-equal nil))
              (expect (ratex-test--contents ";; cost $x+1$\n(setq a \"$y$\")" 'emacs-lisp-mode)
                      :to-equal nil)
              (expect (ratex-test--contents "(setq $x$ 1)" 'emacs-lisp-mode) :to-equal nil)
              (with-temp-buffer
                (emacs-lisp-mode)
                (insert ";; comment $x+1$\n\"string $y+2$\"\n(list $z+3$)")
                (expect (ratex-fragments-in-buffer) :to-equal nil)
                (let ((ratex-detect-in-prog-mode t))
                  (expect (mapcar (lambda (f) (alist-get 'content f))
                                  (ratex-fragments-in-buffer))
                          :to-equal '("z+3")))
                (expect (ratex-fragments-in-buffer) :to-equal nil))))

(describe "ratex-math-detect Group 7: range clamping and >2000-char parity"
          (it "should clamp out-of-bounds range endpoints without crashing or overshooting"
              (with-temp-buffer
                (latex-mode)
                (insert "$x$")
                (expect (mapcar (lambda (f) (alist-get 'content f))
                                (ratex-fragments-in-buffer 1 100))
                        :to-equal '("x")))
              (with-temp-buffer
                (latex-mode)
                (insert "abc $x+1$ def")
                (expect (ratex-fragments-in-buffer 1 6) :to-equal nil))
              (with-temp-buffer
                (latex-mode)
                (insert "abc $$x+1$$ def")
                (expect (ratex-fragments-in-buffer 1 6) :to-equal nil))
              (with-temp-buffer
                (latex-mode)
                (insert "\\$x$")
                (expect (ratex-fragments-in-buffer 2 5) :to-equal nil))
              (with-temp-buffer
                (latex-mode)
                (insert "$$x+1$$")
                (expect (ratex-fragments-in-buffer 2 8) :to-equal nil)))

          (it "should keep ratex-fragment-at-point in parity with ratex-fragments-in-buffer beyond 2000 chars"
              (with-temp-buffer
                (ratex-test--activate-mode 'markdown-mode)
                (insert "```\n" (make-string 2100 ?a) "\n$x+1$\n```\n")
                (goto-char 2108)
                (expect (ratex-fragments-in-buffer) :to-equal nil)
                (expect (ratex-fragment-at-point) :to-be nil))
              (with-temp-buffer
                (ratex-test--activate-mode 'markdown-mode)
                (insert "```\n" (make-string 2100 ?a) "\n```\n$x+1$\n```\nbar\n```\n")
                (goto-char 2112)
                (let ((full (ratex-fragments-in-buffer))
                      (pt (ratex-fragment-at-point)))
                  (expect (length full) :to-be 1)
                  (expect pt :to-equal (car full))
                  (expect (alist-get 'content pt) :to-equal "x+1")))
              (with-temp-buffer
                (latex-mode)
                (insert "\\begin{align}\n" (make-string 2100 ?a) "\nx = 1\n\\end{align}\n")
                (goto-char 2121)
                (let ((full (ratex-fragments-in-buffer))
                      (pt (ratex-fragment-at-point)))
                  (expect (length full) :to-be 1)
                  (expect pt :to-equal (car full))))
              (with-temp-buffer
                (latex-mode)
                (insert "{" (make-string 2100 ?a) " $$} $$")
                (goto-char 2106)
                (expect (ratex-fragments-in-buffer) :to-equal nil)
                (expect (ratex-fragment-at-point) :to-be nil))
              (with-temp-buffer
                (latex-mode)
                (insert "\"" (make-string 2100 ?a) " $x+1$\"")
                (goto-char 2105)
                (let ((full (ratex-fragments-in-buffer))
                      (pt (ratex-fragment-at-point)))
                  (expect (length full) :to-be 1)
                  (expect pt :to-equal (car full))
                  (expect (alist-get 'content pt) :to-equal "x+1")))
              (with-temp-buffer
                (latex-mode)
                (insert "\"" (make-string 2100 ?a) " $\" \"$\"")
                (goto-char 2106)
                (expect (ratex-fragments-in-buffer) :to-equal nil)
                (expect (ratex-fragment-at-point) :to-be nil))))

(provide 'ratex-tests)

;;; ratex-tests.el ends here
