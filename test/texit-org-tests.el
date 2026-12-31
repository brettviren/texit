;;; texit-org-tests.el --- Tests of Org support -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'org)
(require 'texit-org)

(defvar texit-org-tests-directory (file-name-directory (or load-file-name buffer-file-name)))
(defun texit-org-tests-demo (name) (expand-file-name (concat "../demo/" name) texit-org-tests-directory))

(ert-deftest texit-org-export-files ()
  (let ((dir (make-temp-file "texit" t)) (org-export-use-babel nil))
    (unwind-protect
        (progn
          (copy-file (texit-org-tests-demo "paper.org") (file-name-as-directory dir) t)
          (with-current-buffer (find-file-noselect (expand-file-name "paper.org" dir))
            (let ((pdf (texit-org-export-to-pdf)) (html (expand-file-name (texit-org-export-to-html))))
              (should (equal pdf (expand-file-name "paper.pdf" dir)))
              (should (string-prefix-p "%PDF" (texit--bytes pdf)))
              (with-temp-buffer
                (insert-file-contents html)
                (dolist (s '("<math xmlns" "<div>(1)</div>" "<mtext>(3)</mtext>" "href=\"#eq%3Amotion\">(1)</a>" "id=\"eq%3Amotion\"" "<svg xmlns")) (goto-char (point-min)) (should (search-forward s nil t)))
                (goto-char (point-min)) (should-not (re-search-forward "MathJax" nil t))))
            (kill-buffer)))
      (delete-directory dir t))))

(ert-deftest texit-org-logo ()
  "The word TeXiT becomes the macro where TeX and LaTeX do."
  (with-temp-buffer
    (insert "* On TeXiT\nTeXiT, *TeXiT* and \\TeXiT{} are not texit, TeXiTs, ~TeXiT~ or $\\mathrm{TeXiT}$, but like TeX and LaTeX.\n")
    (let ((org-inhibit-startup t)) (org-mode))
    (let ((s (org-export-as 'texit nil nil t)))
      (should (string-search "{On \\TeXiT{}}" s))
      (should (string-search "\\TeXiT{}, \\textbf{\\TeXiT{}} and \\TeXiT{} are not texit, TeXiTs, \\texttt{TeXiT} or \\(\\mathrm{TeXiT}\\), but like \\TeX{} and \\LaTeX{}." s)))))

(ert-deftest texit-org-code ()
  "Inline code with characters that are special to TeX has no errors."
  (dolist (pre '("" "#+latex_header: \\usepackage[T1]{fontenc}\n"))
    (with-temp-buffer
      (insert pre "~(f \"$x^2$\")~ =$x^2$= ~a_b \\c {d} %# & ~ <e> | ^~ and {f} g_h \\ ~ ^ here.\n")
      (let ((org-inhibit-startup t)) (org-mode))
      (let ((doc (texit-typeset (substring-no-properties (org-export-as 'texit)))))
        (should-not (texit-doc-errors doc))
        (should (= 1 (length (texit-doc-pages doc))))))))

(provide 'texit-org-tests)
;;; texit-org-tests.el ends here
