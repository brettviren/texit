;;; texit-render-tests.el --- Compare texit's pages with LaTeX's -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Each file in test/cases is typeset by texit and by LaTeX, and the position
;; of every character and rule is compared.  A file passes if nothing is more
;; than 0.1pt from its place.  TikZ pictures are compared as drawn at 100 dpi:
;; thin lines may differ by a fraction of a pixel.  Files that begin with "% known to differ" are
;; reported, but do not count as failures.
;;
;; Run by test/run-tests, which gives each Emacs a share of the files.

;;; Code:

(require 'texit)
(require 'texit-dvi (expand-file-name "texit-dvi" (file-name-directory (or load-file-name buffer-file-name))))

(defun texit-render-test (file dir)
  "Compare FILE, working in directory DIR; return (STATUS . DETAIL)."
  (let ((copy (expand-file-name (file-name-nondirectory file) dir)))
    (unless (and (file-exists-p copy) (equal (texit--file-text copy) (texit--file-text file))) (copy-file file copy t))
    (condition-case e
        (if (string-prefix-p "tikz" (file-name-nondirectory file)) (texit-render-pixels copy)
          (let* ((r (texit-dvi-check copy)) (bad (cl-remove-if (lambda (p) (eq (nth 1 p) 'same)) (cdr r))))
            (cond (bad (cons 'differs (format "%S" (car bad)))) ((cl-find-if-not (lambda (e) (string-prefix-p "Reference" (car e))) (texit-doc-errors (car r))) (cons 'differs (format "%S" (car (texit-doc-errors (car r)))))) (t (cons 'same (format "%d pages" (length (cdr r))))))))
      (error (cons 'differs (error-message-string e))))))

(defun texit-render-pixels (file)
  "Compare FILE as drawn from texit's PDF and pdflatex's at 100 dpi."
  (let* ((base (file-name-sans-extension file)) (default-directory (file-name-directory file)) (ref (concat base "-ref.pdf")))
    (when (file-newer-than-file-p file ref)
      (call-process "pdflatex" nil nil nil "-interaction=batchmode" (concat "-jobname=" (file-name-base ref)) (file-name-nondirectory file)))
    (texit-pdf-write (texit-typeset (texit--file-text file) :file file) (concat base "-new.pdf"))
    (dolist (k '("ref" "new")) (call-process "pdftoppm" nil nil nil "-r" "100" "-png" "-singlefile" (concat base "-" k ".pdf") (concat base "-" k)))
    (let* ((a (texit--png-samples (texit--read-png (concat base "-ref.png")))) (b (texit--png-samples (texit--read-png (concat base "-new.png")))) (n (length a)) (sum 0) (ink 0))
      (if (/= n (length b)) '(differs . "size")
        (dotimes (i n) (setq sum (+ sum (abs (- (aref a i) (aref b i)))) ink (+ ink (- 255 (aref a i)))))
        (let ((r (/ (* 100.0 sum) (max 1 ink)))) (cons (if (< r 12.0) (quote same) (quote differs)) (format "%.3f%% of the ink" r)))))))

(defun texit-render-tests-batch ()
  "Command line: DIRECTORY FILES."
  (let ((dir (pop command-line-args-left)) (bad 0))
    (dolist (f command-line-args-left)
      (let* ((known (string-prefix-p "% known to differ" (texit--file-text f))) (r (texit-render-test f dir)) (ok (eq (car r) 'same)))
        (princ (format "%s %s: %s\n" (cond (ok (if known "ok (was known to differ)" "ok")) (known "known") (t "FAIL")) (file-name-nondirectory f) (truncate-string-to-width (cdr r) 150)))
        (unless (or ok known) (setq bad (1+ bad)))))
    (setq command-line-args-left nil)
    (kill-emacs (if (> bad 0) 1 0))))

(provide 'texit-render-tests)
;;; texit-render-tests.el ends here
