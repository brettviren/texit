;;; texit-tests.el --- Unit tests of the typesetter -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'texit)

(defvar texit-tests-directory (file-name-directory (or load-file-name buffer-file-name)))
(load (expand-file-name "texit-fuzz" texit-tests-directory) nil t)

(defun texit-tests-text (fragment)
  "The characters that FRAGMENT typesets to, in order."
  (let ((f (texit-typeset-fragment fragment)) r)
    (texit--with-session (texit-fragment-session f)
      (dolist (o (texit--box-ops (texit-fragment-box f))) (when (eq (aref o 0) 'char) (push (logand 255 (aref o 4)) r))))
    (concat (nreverse r))))

(ert-deftest texit-macros ()
  (should (equal (texit-tests-text "\\def\\a#1#2{#2#1}\\a{x}yz") "yxz"))
  (should (equal (texit-tests-text "\\newcommand\\b[2][q]{#1#2}\\b{1}\\b[2]{3}") "q123"))
  (should (equal (texit-tests-text "\\edef\\c{\\number\\numexpr 3*(4+5)\\relax}\\c") "27"))
  (should (equal (texit-tests-text "\\ifnum 3<4 yes\\else no\\fi") "yes"))
  (should (equal (texit-tests-text "\\newcounter{k}\\setcounter{k}{4}\\stepcounter{k}\\Roman{k}\\alph{k}") "Ve")))

(ert-deftest texit-logo ()
  "\\TeXiT starts like \\TeX, and its I is as low as the E."
  (let ((ys (lambda (s) (let ((f (texit-typeset-fragment s)))
                          (should-not (texit-fragment-errors f))
                          (texit--with-session (texit-fragment-session f)
                            (cl-loop for o in (texit--box-ops (texit-fragment-box f)) when (eq (aref o 0) 'char) collect (list (logand 255 (aref o 4)) (aref o 2) (aref o 3))))))))
    (let ((a (funcall ys "\\TeX")) (b (funcall ys "\\TeXiT")))
      (should (equal (concat (mapcar #'car b)) "TEXIT"))
      (should (equal a (take 3 b)))
      (should (equal (mapcar (lambda (c) (= (nth 2 c) (nth 2 (car b)))) b) '(t nil t nil t)))
      (should (= (nth 2 (nth 1 b)) (nth 2 (nth 3 b)))))))

(ert-deftest texit-logos-in-bookmarks ()
  (let ((doc (texit-typeset "\\documentclass{article}\\begin{document}\\section{On \\TeX, \\LaTeX{} and \\TeXiT{} \\textbf{here}}x\\end{document}")))
    (texit--with-session (texit-doc-session doc)
      (should (equal (texit--plain-text (nth 2 (car (texit-doc-toc doc)))) "1 On TeX, LaTeX and TeXiT here")))))

(ert-deftest texit-errors-do-not-stop ()
  (dolist (s '("$\\frac{1" "\\undefinedthing x" "}}}" "\\begin{foo}a" "$x" "\\left(" "a & b" "\\def\\a{\\a\\a}\\a" "\\begin{tabular}{*" "x^2"))
    (let* ((texit-max-steps 100000) (f (texit-typeset-fragment s)))
      (should (texit-fragment-errors f))))
  ;; and leave nothing behind
  (should (equal (texit-tests-text "fine") (concat '(12) "ne")))
  (should-not (texit-fragment-errors (texit-typeset-fragment "$x^2$"))))

(ert-deftest texit-fragment-baseline ()
  (let ((f (texit-typeset-fragment "$y$")))
    (should (> (texit-fragment-depth f) 65536))
    (should (< (texit-fragment-width f) (* 6 65536))))
  (should-not (texit-fragment-depth (texit-typeset-fragment "\\[x\\]"))))

(ert-deftest texit-references-settle ()
  (let ((doc (texit-typeset "\\documentclass{article}\\begin{document}See \\ref{a} on \\pageref{a}.\\newpage\\section{X}\\label{a}\\end{document}")))
    (should-not (texit-doc-errors doc))
    (should (= 2 (length (texit-doc-pages doc))))))

(ert-deftest texit-incremental-equals-fresh ()
  (let ((process-environment (cons "TEXIT_FUZZ_DUMP=" process-environment)))
    (should (= 0 (texit-fuzz (expand-file-name "cases/article-1.tex" texit-tests-directory) 25 (or (getenv "TEXIT_SEED") "5"))))))

(ert-deftest texit-preamble-on-disk ()
  (let* ((texit-cache-directory (make-temp-file "texit" t)) (texit--preambles nil) (texit--fragment-sessions nil)
         (pre "\\documentclass{article}\\usepackage{tikz}\n") (text (concat pre "\\begin{document}\\begin{tikzpicture}\\draw (0,0)--(1,1);\\end{tikzpicture}\\end{document}")))
    (skip-unless (texit--find-in-trees "tikz.sty"))
    (unwind-protect
        (let ((a (texit-fuzz-signature (texit-typeset text))) (d (texit-page-svg (texit-typeset text) 0)))
          (should (directory-files texit-cache-directory nil "\\.state\\'"))
          (setq texit--preambles nil)
          (should (equal a (texit-fuzz-signature (texit-typeset text))))
          (should (equal (replace-regexp-in-string "[cps][0-9]+" "" d) (replace-regexp-in-string "[cps][0-9]+" "" (texit-page-svg (texit-typeset text) 0)))))
      (delete-directory texit-cache-directory t))))

(ert-deftest texit-zlib ()
  (dolist (s (list "" "a" "abcabcabcabcabcabcabcabcabc" (texit--bytes-of 5000 7) (apply #'unibyte-string (cl-loop for i below 3000 collect (% (* i i 7) 251)))))
    (should (equal s (texit--unzlib (texit--zlib (string-to-unibyte s)))))))

(ert-deftest texit-output-files ()
  (let* ((dir (make-temp-file "texit" t)) (tex (expand-file-name "x.tex" dir)))
    (unwind-protect
        (progn
          (write-region "\\documentclass{article}\\begin{document}Hello $x$\\newpage B\\end{document}" nil tex nil 'silent)
          (should (equal (texit-export-file tex 'pdf) (list (expand-file-name "x.pdf" dir))))
          (should (= 2 (length (texit-export-file tex 'svg))))
          (let ((p (texit-export-file tex 'png))) (should (= 2 (length p))) (should (eq 'png (image-type-from-file-header (car p))))))
      (delete-directory dir t))))

;; The .bbl files in bib/ were made by BibTeX.
(defun texit-tests-bibitems (s)
  (mapcar (lambda (x) (string-trim (replace-regexp-in-string "[ \t\n]+" " " (replace-regexp-in-string "%\n *" "" x))))
          (cdr (split-string (replace-regexp-in-string "\\\\end{thebibliography}[^z-a]*" "" s) "\\\\bibitem"))))
(ert-deftest texit-bibliography-styles ()
  (let ((dir (expand-file-name "bib/" texit-tests-directory)))
    (dolist (style '("plain" "unsrt" "alpha" "abbrv" "plainnat" "unsrtnat" "abbrvnat"))
      (let* ((out nil) (keep (lambda (r) (setq out r))))
        (advice-add 'texit--make-bbl :filter-return keep)
        (unwind-protect
            (texit-typeset (format "\\documentclass{article}%s\\begin{document}\\cite{lam} \\cite{knuth81,texbook} \\cite{th,tr,mi,ic,knuth81b,ma}\\bibliographystyle{%s}\\bibliography{works}\\end{document}"
                                   (if (string-suffix-p "nat" style) "\\usepackage{natbib}" "") style)
                           :file (expand-file-name "bib-test.tex" dir))
          (advice-remove 'texit--make-bbl keep))
        (should (equal (texit-tests-bibitems out) (texit-tests-bibitems (texit--file-text (expand-file-name (concat style ".bbl") dir)))))))))

(ert-deftest texit-mathml ()
  (dolist (x '(("$x^2_i$" . "<msubsup><mi>x</mi><mi>i</mi><mn>2</mn></msubsup>") ("\\(a \\over b\\)" . "<mfrac><mi>a</mi><mi>b</mi></mfrac>") ("$12.5$" . "<mn>12.5</mn>")))
    (should (string-search (cdr x) (texit-mathml (car x))))))

(ert-deftest texit-insertions-between-chunks ()
  "Text inserted just where one chunk ends and the next begins is typeset."
  (let* ((texit-cache-directory nil) (file (expand-file-name "cases/article-1.tex" texit-tests-directory))
         (text (with-temp-buffer (insert-file-contents file) (buffer-string)))
         (s (texit-session-create file)) (places (mapcar #'texit-chunk-beg (texit-doc-chunks (texit-session-update s text)))) (n 0))
    (dolist (p (cddr places))
      (setq n (1+ n))
      (let ((new (concat (substring text 0 p) "\n\nNew text.\n\n" (substring text p))))
        (should (equal (texit-fuzz-signature (texit-session-update s new)) (texit-fuzz-signature (texit-session-update (texit-session-create file) new))))
        (texit-session-update s text)))
    (should (> n 4))))

(defun texit-tests-colors (doc n)
  "Fill colors of the characters on page N of DOC, in order without repetition."
  (let (r)
    (dolist (o (texit--with-session (texit-doc-session doc) (texit--box-ops (nth 1 (nth n (texit-doc-pages doc))))))
      (when (eq (aref o 0) 'char) (let ((c (aref (aref o 1) 1))) (unless (equal c (car r)) (push c r)))))
    (nreverse r)))

(ert-deftest texit-color-interrupted ()
  "A drawing that is given up half way does not color what is drawn later."
  (let ((red (texit-typeset "\\documentclass{article}\\usepackage{xcolor}\\begin{document}A \\textcolor{red}{red} word.\\end{document}"))
        (plain (texit-typeset "\\documentclass{article}\\begin{document}Plain.\\end{document}")))
    (should (equal (texit-tests-colors red 0) '("#000000" "#ff0000" "#000000")))
    (dotimes (k 3)
      (let ((n 0) (f (symbol-function 'texit--literal)))
        (catch 'key
          (cl-letf (((symbol-function 'texit--literal) (lambda (&rest a) (apply f a) (when (> (setq n (1+ n)) k) (throw 'key nil)))))
            (texit-page-svg red 0))))
      (should-not texit--color-stack)
      (should (equal (texit-tests-colors plain 0) '("#000000"))))))

(ert-deftest texit-color-across-pages ()
  "Color goes on after a page break and ends where it should."
  (let ((doc (texit-typeset (concat "\\documentclass{article}\\usepackage{xcolor}\\begin{document}{\\color{red}" (apply #'concat (make-list 700 "words ")) "\\par}\n\nBlack again.\\end{document}"))))
    (should (= 2 (length (texit-doc-pages doc))))
    (should (equal (texit-tests-colors doc 1) '("#ff0000" "#000000")))
    ;; Drawn alone and drawn again it is the same.
    (should (equal (texit-tests-colors doc 1) '("#ff0000" "#000000")))
    (should (equal (car (texit-tests-colors doc 0)) "#ff0000"))
    ;; Red at the end of the first page is not still there after the second.
    (should (equal (texit-tests-colors doc 1) '("#ff0000" "#000000")))))

;; Package managers put links to, or copies of, the Lisp files into one
;; directory, with "tex" and "fonts" beside them if the recipe says so.
(defun texit-tests-installed (data)
  "Typeset in an Emacs where texit is installed with the directories DATA.
Return what it prints."
  (let* ((top (file-name-directory (directory-file-name texit-tests-directory)))
         (dir (file-name-as-directory (make-temp-file "texit-build" t))))
    (unwind-protect
        (progn
          (dolist (f (directory-files (expand-file-name "lisp" top) t "\\`texit.*\\.elc?\\'"))
            (if (string-suffix-p ".elc" f) (copy-file f dir t) (make-symbolic-link f dir)))
          (dolist (d data)
            (make-directory (expand-file-name d dir))
            (dolist (f (directory-files (expand-file-name d top) t "\\`[^.]"))
              (make-symbolic-link f (file-name-as-directory (expand-file-name d dir)))))
          (with-temp-buffer
            (call-process (expand-file-name invocation-name invocation-directory) nil t nil "-Q" "--batch" "-L" dir "-l" "texit"
                          ;; Without TeX trees, so that fonts have to be the bundled ones.
                          "--eval" "(setq texit--trees nil texit-cache-directory nil)"
                          "--eval" "(let ((f (texit-typeset-fragment \"$x^2$\"))) (texit--library-stamp) (princ (format \"%S %S %S\" (equal texit-directory texit-lisp-directory) (texit-fragment-errors f) (file-name-directory (texit--font-file \"cmmi10\" \".pfb\")))))")
            (string-replace dir "DIR/" (buffer-string))))
      (delete-directory dir t))))

(ert-deftest texit-installed-as-package ()
  (should (equal (texit-tests-installed '("tex" "fonts")) "t nil \"DIR/fonts/\""))
  (should (string-match-p "recipe needs :files" (texit-tests-installed nil))))

(provide 'texit-tests)
;;; texit-tests.el ends here
