;;; texit-preview-tests.el --- Tests of the previews -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'org)
(require 'texit-preview)

(defmacro texit-preview-tests-with (mode text &rest body)
  (declare (indent 2))
  `(let ((texit-cache-directory nil) (org-inhibit-startup t))
     (with-temp-buffer
       (insert ,text) (funcall ,mode) (goto-char (point-max))
       (switch-to-buffer (current-buffer))
       (setq texit-preview-mode t)
       ,@body)))
(defun texit-preview-tests-overlays ()
  (sort (cl-remove-if-not (lambda (o) (overlay-get o 'texit-preview)) (overlays-in (point-min) (point-max))) (lambda (a b) (< (overlay-start a) (overlay-start b)))))
(defun texit-preview-tests-texts () (mapcar (lambda (o) (buffer-substring-no-properties (overlay-start o) (overlay-end o))) (texit-preview-tests-overlays)))

(ert-deftest texit-preview-org ()
  (texit-preview-tests-with #'org-mode "#+latex_header: \\newcommand{\\foo}{x^2}\nA $\\foo$ and \\(b\\), but ~$c$~ costs $5.\n\n\\begin{equation}\na=b\n\\end{equation}\n\n#+begin_src sh\necho $x$\n#+end_src\n\\[z\\]\nend"
    (texit-preview-buffer)
    (should (equal (texit-preview-tests-texts) '("$\\foo$" "\\(b\\)" "\\begin{equation}\na=b\n\\end{equation}" "#+begin_src sh\necho $x$\n#+end_src" "\\[z\\]")))
    (dolist (o (texit-preview-tests-overlays)) (should (eq 'image (car-safe (overlay-get o 'display)))))
    ;; The macro came from the header.
    (should-not (overlay-get (car (texit-preview-tests-overlays)) 'help-echo))
    ;; Point opens a fragment, typing in it changes the image next to it.
    (goto-char (point-min)) (search-forward "$\\fo") (texit-preview--post-command)
    (let ((o (car (texit-preview-tests-overlays))) s)
      (should (null (overlay-get o 'display))) (setq s (overlay-get o 'after-string)) (should s)
      (search-forward "o") (insert "+1") (texit-preview-buffer)
      (setq o (car (texit-preview-tests-overlays)))
      (should (equal (car (texit-preview-tests-texts)) "$\\foo+1$"))
      (should-not (equal-including-properties s (overlay-get o 'after-string)))
      (goto-char (point-max)) (texit-preview--post-command)
      (should (overlay-get o 'display)) (should-not (overlay-get o 'after-string)))))

(ert-deftest texit-preview-latex ()
  (texit-preview-tests-with #'latex-mode "\\documentclass{article}\\newcommand\\foo{y}\n\\begin{document}\n% $no$\nCosts 5\\$ and $\\foo$. $$q$$ \\verb|$v$|\n\\begin{align}\na&=b\\\\ c&=d\n\\end{align}\n\\begin{verbatim}\n$x$\n\\end{verbatim}\n\\begin{equation} e \\end{equation}\n\\begin{tabular}{l}$a$\\end{tabular}\n\\end{document}\n"
    (texit-preview-buffer)
    (should (equal (mapcar (lambda (s) (substring s 0 3)) (texit-preview-tests-texts)) '("$\\f" "$$q" "\\be" "\\be" "\\be" "\\be")))
    (should (equal (mapcar (lambda (o) (overlay-get o 'texit-number)) (texit-preview-tests-overlays)) '(nil nil 1 nil 3 nil)))
    (should (equal (mapcar (lambda (o) (and (overlay-get o 'before-string) t)) (texit-preview-tests-overlays)) '(nil t t nil t t)))
    (dolist (o (texit-preview-tests-overlays)) (should (overlay-get o 'display)))))

(ert-deftest texit-preview-error-keeps-source ()
  (texit-preview-tests-with #'org-mode "A $\\undefinedmacro x$ b"
    (texit-preview-buffer)
    (let ((o (car (texit-preview-tests-overlays))))
      (should-not (overlay-get o 'display)) (should (string-match-p "ndefined" (overlay-get o 'help-echo))))))

(ert-deftest texit-preview-part-of-a-fragment ()
  "The part of the buffer to look at may end inside a fragment."
  (with-temp-buffer
    (let ((org-inhibit-startup t)) (org-mode))
    (insert "Text.\n\n\\begin{align}\na &= b\\\\\nc &= d\n\\end{align}\n\nMore $x$.\n")
    (should (= 1 (length (texit-preview-fragments (point-min) 30))))
    (should (= 2 (length (texit-preview-fragments (point-min) (point-max)))))))

(defun texit-preview-tests-types () (mapcar (lambda (o) (overlay-get o 'texit-type)) (texit-preview-tests-overlays)))

(ert-deftest texit-preview-org-elements ()
  "Tables and blocks are shown as a whole, with their captions."
  (texit-preview-tests-with #'org-mode
      "Text $x$.\n\n#+caption: One $y$\n| a | $b$ |\n| *c* | [[https://example.org][d]] |\n\n#+begin_src emacs-lisp :exports none\n(foo $x$)\n\n(bar)\n#+end_src\n\n#+RESULTS:\n| 1 |\n\n#+begin_quote\nWord $q$.\n\n\\begin{equation}\na\n\\end{equation}\n#+end_quote\n\n#+begin_note\nMind it.\n#+end_note\n\n- item\n  #+caption: Two\n  | e |\n\n\\begin{equation}\nb\n\\end{equation}\n\n#+begin_quote\n#+end_quote\n\n#+begin_example\n#+end_example\n\nend"
    (texit-preview-buffer)
    (should (equal (texit-preview-tests-types) '(nil table src-block table quote-block special-block table nil example-block)))
    (should (equal (mapcar (lambda (o) (overlay-get o 'texit-number)) (texit-preview-tests-overlays))
                   '(nil (("table" . 1)) nil nil (("equation" . 1)) nil (("table" . 2)) 2 nil)))
    ;; What is around a table is not hidden, and an empty block stays.
    (should (equal (nth 3 (texit-preview-tests-texts)) "| 1 |"))
    (let ((l (texit-preview-tests-overlays)))
      (dolist (o l) (should-not (overlay-get o 'help-echo)))
      (dolist (o (butlast l)) (should (eq 'image (car-safe (overlay-get o 'display)))))
      (should-not (overlay-get (car (last l)) 'display))
      ;; Tables are centered, text is not.
      (should (equal (mapcar (lambda (o) (and (overlay-get o 'before-string) t)) l) '(nil t nil t nil nil t t nil))))
    ;; From the middle of a block, it is found, and not what is in it.
    (let ((b (progn (goto-char (point-min)) (search-forward "(bar)") (point))))
      (should (equal 'src-block (nth 2 (car (texit-preview-fragments b (1+ b)))))))
    ;; Point shows the source, with the result below it.
    (goto-char (point-min)) (search-forward "(foo") (texit-preview--post-command)
    (let ((o (nth 2 (texit-preview-tests-overlays))))
      (should-not (overlay-get o 'display)) (should (string-prefix-p "\n" (overlay-get o 'after-string)))
      (goto-char (point-max)) (texit-preview--post-command) (should (overlay-get o 'display)))
    ;; Without the elements there is the math in them.
    (let ((texit-preview-org-elements nil)) (texit-preview-buffer) (should-not (delq nil (texit-preview-tests-types))) (should (= 6 (length (texit-preview-tests-texts)))))))

(ert-deftest texit-preview-latex-environments ()
  (texit-preview-tests-with #'latex-mode "\\documentclass{article}\n\\newenvironment{note}{\\textbf{N}}{}\n\\begin{document}\n\\begin{table}[t]\\caption{A}\\begin{tabular}{l}$x$\\end{tabular}\\end{table}\n\\begin{quote}Some $x$.\\end{quote}\n\\begin{note}It\\end{note}\n\\begin{verbatim}\n$x$\n\\end{verbatim}\n\\begin{comment}\n$x$\n\\end{comment}\n\\begin{table}\\caption{B}\\end{table}\n\\end{document}"
    (texit-preview-buffer)
    (should (equal (texit-preview-tests-types) '("table" "quote" "note" "verbatim" "table")))
    (should (equal (mapcar (lambda (o) (overlay-get o 'texit-number)) (texit-preview-tests-overlays)) '((("table" . 1)) nil nil nil (("table" . 2)))))
    (dolist (o (texit-preview-tests-overlays)) (should-not (overlay-get o 'help-echo)) (should (overlay-get o 'display)))
    ;; A float is there, although nothing puts it on a page.
    (should (> (texit-fragment-height (cadr (texit-preview-image "\\begin{table}\\caption{A}\\end{table}" nil "table"))) (* 5 65536)))))

(defun texit-preview-tests-pixels (frag)
  "Extent (LEFT TOP RIGHT BOTTOM) in pt of the pixels that FRAG draws.
Everything is drawn, whether or not it is within the size of FRAG."
  (texit--with-session (texit-fragment-session frag)
    (let* ((m 60) (w (+ m m 360)) (h (+ m m (ceiling (/ (texit--box-height (texit-fragment-box frag)) 65536.0))))
           (texit--png-w w) (texit--png-h h) (texit--png-buf (texit--bytes-of (* w h 3) 255)) l tp r b)
      (texit--draw (texit--box-ops (texit-fragment-box frag)) 1.0 (* -65536 m) (* -65536 m))
      (dotimes (y h)
        (dotimes (x w)
          (when (< (aref texit--png-buf (* 3 (+ x (* y w)))) 160)
            (setq l (min x (or l x)) r (max x (or r x)) tp (or tp y) b y))))
      (list (- l m) (- tp m) (- (1+ r) m) (- (1+ b) m)))))

(ert-deftest texit-preview-whole-pictures ()
  "The preview of a picture shows all of it and little else."
  (skip-unless (texit--find-file "tikz.sty"))
  (dolist (body '("\\draw[->] (-1,0) -- (2,0) node[right] {$x$}; \\draw[->] (0,-1) -- (0,1) node[above] {$y$};"
                  "\\draw[thick] plot[domain=0:6,samples=20] (\\x,{2*cos(2*\\x r)}) node[above] {$c$};"
                  "\\node[rotate=90] at (0,0) {a long rotated text}; \\node at (1,0) {b};"
                  "\\node[scale=3] at (0,0) {Big}; \\draw[line width=8pt] (0,-1) -- (3,-1);"
                  "\\clip (0,0) rectangle (2,1); \\fill (1,0) circle (3); \\node[white] at (1,.5) {c};"
                  "\\begin{scope}[rotate=30,xscale=2] \\draw (0,0) rectangle (1,1); \\node at (0,0) {o}; \\end{scope}"
                  "\\shade[left color=black,right color=blue] (-1,-1) rectangle (1,0); \\node at (0,1) {s};"))
    (ert-info (body)
      (let* ((f (texit-typeset-fragment (concat "\\begin{tikzpicture}" body "\\end{tikzpicture}") :preamble "\\documentclass{article}\\usepackage{tikz}"))
             (x (/ (texit-fragment-x f) 65536.0)) (y (/ (texit-fragment-y f) 65536.0))
             (crop (list x y (+ x (/ (texit-fragment-width f) 65536.0)) (+ y (/ (texit-fragment-height f) 65536.0)))) (pixels (texit-preview-tests-pixels f)))
        (should-not (texit-fragment-errors f))
        ;; A pixel is a point here; characters have some space around them.
        (cl-loop for c in crop for p in pixels for sign in '(1 1 -1 -1)
                 do (ert-info ((format "crop %S pixels %S" crop pixels)) (should (< -1.5 (* sign (- p c)) 5))))))))

(provide 'texit-preview-tests)
;;; texit-preview-tests.el ends here
