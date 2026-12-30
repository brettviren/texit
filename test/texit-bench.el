;;; texit-bench.el --- Speed of texit and of the TeX programs -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'texit)

(defvar texit-bench-dir nil)

(defmacro texit-bench-time (n &rest body)
  "Shortest time in seconds of N runs of BODY."
  (declare (indent 1))
  `(let ((best 1e9)) (dotimes (_ ,n) (garbage-collect) (let ((t0 (float-time))) ,@body (setq best (min best (- (float-time) t0))))) best))

(defun texit-bench-row (what &rest cells)
  (princ (format "%-46s %s\n" what (mapconcat (lambda (c) (format "%10s" (if (numberp c) (format "%.3f s" c) c))) cells " "))))

(defun texit-bench-run (prog &rest args)
  (let ((default-directory texit-bench-dir)) (apply #'call-process prog nil nil nil args)))

(defun texit-bench-latex (file runs)
  "Time of RUNS runs of pdflatex on FILE."
  (if (not (executable-find "pdflatex")) "-"
    (let ((b (file-name-base file)))
      (texit-bench-time 2
        (dolist (e '("aux" "toc" "out")) (let ((f (expand-file-name (concat b "." e) texit-bench-dir))) (when (file-exists-p f) (delete-file f))))
        (dotimes (_ runs) (texit-bench-run "pdflatex" "-interaction=batchmode" (expand-file-name file)))))))

(defun texit-bench-document (file)
  (let* ((text (texit--file-text file)) (doc nil) (out (expand-file-name "bench.pdf" texit-bench-dir)) cold full pdf edit)
    (let ((texit-cache-directory nil)) (setq cold (texit-bench-time 1 (setq texit--preambles nil) (setq doc (texit-typeset text :file file)))))
    (setq full (texit-bench-time 2 (setq doc (texit-typeset text :file file)))
          pdf (texit-bench-time 2 (texit-pdf-write doc out)))
    (let* ((s (texit-doc-session doc)) (p (or (string-match "\n\n" text (/ (length text) 2)) (string-match "\\\\end{document}" text))) (i 0))
      (setq edit (texit-bench-time 5 (setq i (1+ i)) (let ((d (texit-session-update s (concat (substring text 0 p) (format " word%d" i) (substring text p))))) (texit-page-svg d (/ (length (texit-doc-pages d)) 2))))))
    (texit-bench-row (format "%s (%d pages)" (file-name-nondirectory file) (length (texit-doc-pages doc)))
                     cold full pdf edit (texit-bench-latex file 1) (texit-bench-latex file 3))))

(defun texit-bench-fragments ()
  (let* ((forms (cl-loop for i from 1 to 100 collect (format (pcase (% i 4) (0 "$\\int_0^{%d} x^2\\,dx$") (1 "$\\frac{a_{%d}}{b+c}$") (2 "\\[\\sum_{i=1}^{%d} \\sqrt{i}\\]") (_ "$\\alpha_{%d}+\\beta$")) i)))
         (new (progn (texit-typeset-fragment "$x$") (texit-bench-time 2 (dolist (f forms) (texit-fragment-svg (texit-typeset-fragment f))))))
         (tex (expand-file-name "frag.tex" texit-bench-dir)) one all)
    (when (executable-find "dvipng")
      (write-region (concat "\\documentclass{article}\\usepackage{amsmath,amssymb,graphicx,xcolor,hyperref}\\pagestyle{empty}\\begin{document}" (mapconcat #'identity forms "\\newpage ") "\\end{document}") nil tex nil 'silent)
      (setq all (texit-bench-time 1 (texit-bench-run "latex" "-interaction=batchmode" tex) (texit-bench-run "dvipng" "-q" "-D" "150" "-T" "tight" "-o" "frag-%d.png" "frag.dvi")))
      (write-region (concat "\\documentclass{article}\\usepackage{amsmath,amssymb,graphicx,xcolor,hyperref}\\pagestyle{empty}\\begin{document}" (car forms) "\\end{document}") nil tex nil 'silent)
      (setq one (texit-bench-time 2 (texit-bench-run "latex" "-interaction=batchmode" tex) (texit-bench-run "dvipng" "-q" "-D" "150" "-T" "tight" "-o" "frag-%d.png" "frag.dvi"))))
    (princ "\nFragments\n")
    (texit-bench-row "" "texit" "latex+dvipng")
    (texit-bench-row "100 formulas, one by one" new (if one (* 100 one) "-"))
    (texit-bench-row "100 formulas, one run of LaTeX" new (or all "-"))))

;; The live modes, in an Org file.
(declare-function texit-edit-mode "texit-edit")
(declare-function texit-org-export-to-pdf "texit-org")
(defvar texit-edit--entries)
(defun texit-bench-org (file)
  "Time what happens in the Org FILE while it is edited."
  (require 'org) (require 'texit-org) (require 'texit-edit)
  (let* ((org-inhibit-startup t) (copy (expand-file-name (file-name-nondirectory file) texit-bench-dir)) export start key move)
    (copy-file file copy t)
    (with-current-buffer (find-file-noselect copy)
      (switch-to-buffer (current-buffer))
      (setq export (texit-bench-time 1 (texit-org-export-to-pdf)) start (texit-bench-time 1 (texit-edit-mode 1)))
      (goto-char (/ (point-max) 2)) (re-search-forward "[a-z] [a-z]") (run-hooks 'post-command-hook)
      (setq key (texit-bench-time 10 (insert "x") (setq this-command 'self-insert-command) (run-hooks 'post-command-hook))
            move (texit-bench-time 10 (forward-char) (setq this-command 'forward-char) (run-hooks 'post-command-hook)))
      (texit-edit-mode -1) (set-buffer-modified-p nil))
    (texit-bench-row (file-name-nondirectory file) export start key move)))

(defun texit-bench-batch ()
  "Command line: DIRECTORY FILES."
  (setq texit-bench-dir (file-name-as-directory (pop command-line-args-left)))
  (princ (format "Loading the kernel: %.3f s\n\nDocuments\n" (texit-bench-time 1 (texit--load-kernel))))
  (texit-bench-row "" "cold" "again" "+ PDF" "after edit" "pdflatex" "3 runs")
  (dolist (f command-line-args-left) (unless (string-suffix-p ".org" f) (texit-bench-document f)))
  (texit-bench-fragments)
  (princ "\nOrg, typed into the typeset document\n")
  (texit-bench-row "" "export PDF" "mode on" "a key" "a move")
  (dolist (f command-line-args-left) (when (string-suffix-p ".org" f) (texit-bench-org f)))
  (princ "
cold: with nothing cached, references settled.   again: with the preamble known.
after edit: a word typed in the middle, and that page drawn as SVG.
pdflatex needs three runs to settle references and contents.\n")
  (setq command-line-args-left nil))

(provide 'texit-bench)
;;; texit-bench.el ends here
