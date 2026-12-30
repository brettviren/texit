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
    (should (equal (texit-preview-tests-texts) '("$\\foo$" "\\(b\\)" "\\begin{equation}\na=b\n\\end{equation}" "\\[z\\]")))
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
    (should (equal (mapcar (lambda (s) (substring s 0 3)) (texit-preview-tests-texts)) '("$\\f" "$$q" "\\be" "\\be" "\\be")))
    (should (equal (mapcar (lambda (o) (overlay-get o 'texit-number)) (texit-preview-tests-overlays)) '(nil nil 1 3 nil)))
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

(provide 'texit-preview-tests)
;;; texit-preview-tests.el ends here
